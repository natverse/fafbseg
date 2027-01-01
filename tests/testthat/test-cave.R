test_that("bind_pages joins id columns of different types", {
  bigid <- "720575940621039145"
  page <- function(id) data.frame(id=id, n=seq_along(id))
  out <- bind_pages(list(page(5L), page(3e9), page(bit64::as.integer64(bigid)),
                         page(NA_real_)))
  expect_s3_class(out$id, "integer64")
  expect_identical(as.character(out$id), c("5", "3000000000", bigid, NA))
  expect_identical(out$n, rep(1L, 4))
  # no change when there are no integer64 columns
  expect_identical(bind_pages(list(page(5L), page(3e9)))$id, c(5, 3e9))
  expect_equal(nrow(bind_pages(list())), 0L)
  # doubles that may have been rounded are still an error
  expect_error(bind_pages(list(page(2^60), page(bit64::as.integer64(bigid)))),
               "combine")
})

skip_if_flywire_materialize_unavailable(
  message = "Skipping CAVE tests: FlyWire materialize service unavailable"
)

test_that("cave query", {
  expect_message(res <- flywire_cave_query('nuclei_v1', datastack_name = 'flywire_fafb_production', limit=10, version = 349),
            'no longer available')
  expect_equal(
    c(
      7393349L,
      7416439L,
      7415038L,
      7415013L,
      7415848L,
      7415851L,
      7415718L,
      7415838L,
      7415441L,
      4282686L
    ),
    res$id
  )

  expect_message(res2 <- flywire_cave_query('nuclei_v1', datastack_name = 'flywire_fafb_production', version = 349, filter_in_dict = list(id=7393349)),
                 'no longer available')
  expect_equal(
    res2, res[1,]
  )

  expect_true(nrow(pnv10 <- flywire_cave_query('proofread_neurons_view', limit = 10))==10)
  expect_equal(
    flywire_cave_query('proofread_neurons_view', limit = 10, version = 'latest'),
    pnv10)

  expect_error(flywire_cave_query('proofread_neurons_view', limit = 10, timestamp = 'now'))

  expect_warning(expect_s3_class(class = 'data.frame',
    mbon012 <- flywire_cave_query("cambridge_celltypes_v2", version=783, timetravel = T,
                       filter_regex_dict = c(tag='MBON0[12]'))
    ))

  expect_in(mbon012$pt_root_id,
            mbon012.ids <- flywire_ids('/type:MBON0[12]', version = 783, use_static=T))

  expect_in(flywire_cave_query('cambridge_celltypes_v2',
                     filter_in_dict = list(pt_root_id=mbon012.ids), version=783L)$tag,
            c("MBON01", "MBON02"))

  expect_in(flywire_cave_query(
    table = 'cambridge_celltypes_v2',
    filter_in_dict = list(pt_root_id=mbon012.ids),
    version=783L, live = 2, allow_missing_lookups=T)$tag,
            c("MBON01", "MBON02"))

  expect_warning(expect_error(
    flywire_cave_query("cambridge_celltypes_v2", version=783, timetravel = T,
      filter_regex_dict = c(tag='MBON0[12]'),
      select_columns = c("id", "pt_root_id", "tag"))
  ))
  # see https://flywire-forum.slack.com/archives/C01M4LP2Y2D/p1757233474782829
  # created, deleted
  expect_silent(
    flywire_cave_query("cambridge_celltypes_v2", version=783, timetravel = T,
                       filter_regex_dict = list(cambridge_celltypes_v2=list(tag='MBON0[12]')),
                       select_columns = list(cambridge_celltypes_v2=c("id", "pt_root_id", "pt_supervoxel_id","tag", "created", "deleted")))
  )

})

test_that("flywire_synapse_query bounding box + surf", {
  # KC used in other tests, valid at materialisation version 783. Synapse id
  # 182528727 (this KC -> 720575940624694503) has post_pt_position (nm)
  # ~ 551192,162228,69200. Pinning to v783 keeps the root ids stable.
  kc <- "720575940628367836"
  ctr <- c(551192, 162228, 69200)
  bb <- rbind(ctr - 500, ctr + 500)

  # default fafbseg_colnames=TRUE: synapse id -> offset, pt_root_id -> id etc.
  syn <- flywire_synapse_query(pre_ids = kc, bounding_box = bb, version = 783L)
  expect_s3_class(syn, "data.frame")
  expect_true(all(c("offset", "pre_id", "post_id", "pre_svid") %in% colnames(syn)))
  expect_true("182528727" %in% as.character(syn$offset))
  expect_true(kc %in% as.character(syn$pre_id))
  # every returned post position must lie inside the (voxel-converted) box
  pp <- nat::xyzmatrix(syn$post_pt_position)
  expect_true(all(pp[, 1] >= bb[1, 1] & pp[, 1] <= bb[2, 1]))

  # a tight surface around the synapse narrows the result to just that synapse
  surf <- nat::boundingbox(rbind(ctr - 50, ctr + 50))
  syn2 <- flywire_synapse_query(pre_ids = kc, surf = surf, version = 783L,
                                fafbseg_colnames = FALSE)
  expect_equal(as.character(syn2$id), "182528727")

  # invert_surf drops it again
  syn3 <- flywire_synapse_query(pre_ids = kc, bounding_box = bb, surf = surf,
                                invert_surf = TRUE, version = 783L,
                                fafbseg_colnames = FALSE)
  expect_false("182528727" %in% as.character(syn3$id))
})

test_that("flywire_synapse_query tiles a spatial region losslessly", {
  # The tiling path is only taken for a pure spatial query (no pre/post ids).
  # On flywire such an unrestricted bounding-box scan over the full synapse
  # table is prohibitively slow, so we exercise tiling on the smaller aedes
  # datastack, where it is fast. Skips cleanly if those credentials/datastack
  # are unavailable. Synapse `id` is a stable annotation id (root ids drift), so
  # we compare id sets rather than raw counts.
  ds <- "wclee_aedes_brain"
  fac <- try(flywire_cave_client(datastack_name = ds), silent = TRUE)
  skip_if(inherits(fac, "try-error"), paste("datastack", ds, "unavailable"))

  bb <- rbind(c(205000, 155000, 170000), c(215000, 165000, 180000))

  # baseline: a single un-paged request (slab_size huge -> one slab)
  base <- try(flywire_synapse_query(bounding_box = bb, datastack_name = ds,
                                    fetch_all_rows = TRUE, slab_size = 1e9,
                                    fafbseg_colnames = FALSE, progress = FALSE),
              silent = TRUE)
  skip_if(inherits(base, "try-error"), "aedes synapse query failed")
  expect_s3_class(base, "data.frame")
  skip_if(nrow(base) < 4, "too few synapses in test box to exercise tiling")

  # force several slabs: slab_size ~ 1/3 of the rows splits the box into multiple
  # contiguous slabs along its longest axis, bisected further if any overflows
  ss <- max(1L, as.integer(floor(nrow(base) / 3)))
  tiled <- flywire_synapse_query(bounding_box = bb, datastack_name = ds,
                                 fetch_all_rows = TRUE, slab_size = ss,
                                 fafbseg_colnames = FALSE, progress = FALSE)

  # tiling recovers exactly the same synapses (lossless) and de-duplicates the
  # rows sitting on shared slab seams (the CAVE spatial filter is inclusive at
  # both ends)
  expect_false(any(duplicated(tiled$id)))
  expect_setequal(tiled$id, base$id)
})

test_that("flywire_timestamp", {
  expect_equal(as.numeric(flywire_timestamp(349)), 1650269400.14127)
  expect_equal(flywire_timestamp(349),
               flywire_timestamp(timestamp = 1650269400.14127))
  expect_equal(flywire_timestamp(timestamp = "2022-04-18 08:10:00 UTC"),
               flywire_timestamp(timestamp = 1650269400))
  expect_warning(flywire_timestamp(timestamp = "2022-04-18 08:10:00"))
  expect_error(flywire_timestamp(1, 2))
  expect_null(flywire_timestamp())
  # now -> current time, convert=F python object
  expect_is(flywire_timestamp(timestamp = 'now', convert = F), "datetime.date")
})

test_that("drop_if_row_limited only discards genuine row limits (#246)", {
  # No warning: result passes through.
  expect_equal(drop_if_row_limited(data.frame(a = 1:2)), data.frame(a = 1:2))

  # A row limit discards the result and says so.
  limited <- function() {
    warning("201 - \"Limited query to 5 rows")
    data.frame(a = 1)
  }
  expect_warning(res <- drop_if_row_limited(limited()),
                 "exceeded row limit")
  expect_null(res)

  # An unrelated warning keeps the result and is passed on rather than being
  # relabelled as a row limit. This is the pandas deprecation case.
  noisy <- function() {
    warning("FutureWarning: Index.format is deprecated")
    data.frame(a = 1:3)
  }
  expect_warning(res <- drop_if_row_limited(noisy()), "Index.format")
  expect_equal(nrow(res), 3L)

  # Both kinds together: still treated as a row limit.
  both <- function() {
    warning("FutureWarning: Index.format is deprecated")
    warning("row limit reached")
    data.frame(a = 1)
  }
  expect_null(suppressWarnings(drop_if_row_limited(both())))
})

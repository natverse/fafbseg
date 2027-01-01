test_that("flywire_nuclei matches nucleus ids whatever their type", {
  skip_if_not_installed("mockery")
  bigid <- "72057594037927937"
  fetch <- function(ids, res) {
    sent <- NULL
    mockery::stub(flywire_nuclei, "nucleus_table_name", "nuclei")
    mockery::stub(flywire_nuclei, "standard_nuclei", function(x) x)
    mockery::stub(flywire_nuclei, "flywire_cave_query",
                  function(table, filter_in_dict, ...) {
                    sent <<- filter_in_dict$id
                    res
                  })
    list(res=flywire_nuclei(nucleus_ids=ids, rawcoords=FALSE), sent=sent)
  }
  for(x in list(c(7L, 100000L), c(3e9, 100000),
                bit64::as.integer64(c(bigid, "100000")))) {
    # the server's order differs from ours
    df <- data.frame(id=x, volume=1:2)[2:1,]
    chids <- nat.utils::id2char(x)
    for(ids in list(x, chids)) {
      out <- fetch(ids, df)
      expect_identical(as.character(out$sent), chids)
      expect_s3_class(out$res$id, "integer64")
      expect_setequal(as.character(out$res$id), chids)
      expect_identical(out$res$volume[match(chids, as.character(out$res$id))], 1:2)
    }
  }
  expect_equal(nrow(fetch(1:2, data.frame())$res), 0L)
})

test_that("flywire nuclei works", {
  token=try(chunkedgraph_token(), silent = TRUE)
  skip_if_not_installed('reticulate')
  skip_if(inherits(token, "try-error"),
          "Skipping live flywire tests")
  skip_if_not(reticulate::py_module_available("cloudvolume"),
              "Skipping live flywire tests requiring python cloudvolume module")
  skip_if_flywire_materialize_unavailable(
    "Skipping live flywire nuclei tests: materialize service unavailable"
  )

  # make sure this an up to date root id
  rid=flywire_rootid('80999991094644060')
  expect_equal(nrow(n1 <- flywire_nuclei(rid, rawcoords = T)), 1L)
  expect_equal(flywire_nearest_nuclei(n1$pt_position, rawcoords = T)[1:ncol(n1)], n1)
})

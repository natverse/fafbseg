test_that("dr_fafbseg works", {
  expect_output(dr_fafbseg(), "java", ignore.case=TRUE)
})

test_that("python report copes without python or any python packages", {
  config=NULL
  local_mocked_bindings(
    py_discover_config=function(...) {
      expect_equal(Sys.getenv("RETICULATE_USE_MANAGED_VENV"), "no")
      config
    },
    py_list_packages=function(...)
      data.frame(package=character(), version=character(),
                 requirement=character(), channel=character()),
    .package="reticulate"
  )
  local_mocked_bindings(check_reticulate=function(...) invisible(FALSE))
  withr::local_envvar(RETICULATE_USE_MANAGED_VENV=NA)
  expect_output(expect_null(suppressMessages(py_report())), "No python found")

  config="a python with no packages"
  expect_s3_class(rep <- py_report(silent = TRUE), "data.frame")
  expect_false(any(rep$installed))
  expect_true("caveclient" %in% rep$package)
})

test_that("pyids2bit64 works", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  reticulate::py_run_string('import numpy as np')

  sids=c("720575940625861628","720575940621611957")
  sids64=bit64::as.integer64(c("720575940625861628","720575940621611957"))
  expr=sprintf("np.array([%s])", paste(sids, collapse=","))
  pyids=reticulate::py_eval(expr, convert = F)

  expect_equal(pyids2bit64(pyids, as_character = T), sids)
  expect_equal(pyids2bit64(pyids, as_character = F), sids64)
  expect_equal(pyids2bit64(pyids[0], as_character = T), sids[1])
  expect_equal(pyids2bit64(pyids[1], as_character = T), sids[2])
  expect_equal(pyids2bit64(rids2pyint(sids, numpyarray = T), as_character = F),
               sids64)
  expect_equal(pyids2bit64(rids2pyint(sids64, numpyarray = T), as_character = F),
               sids64)
  expect_equal(pyids2bit64(rids2pyint(sids64[1], numpyarray = T), as_character = F),
               sids64[1])
  expect_equal(pyids2bit64(reticulate::py_eval("[9223372036854775807]", convert = F)),
                           "9223372036854775807")
  expect_error(pyids2bit64(
    reticulate::py_eval("np.array([9223372036854775808])", convert = F)),
    "int64 overflow")
})

test_that("rids2pyint sends every id exactly", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("numpy"))

  sent <- function(...) pyids2bit64(rids2pyint(...))
  # as.character(1e5) is "1e+05", which used to be sent as 1
  expect_equal(sent(c(1e5, 3e9, 7)), c("100000", "3000000000", "7"))
  expect_equal(sent(100000L), "100000")
  expect_equal(sent("720575940621039145"), "720575940621039145")
  expect_equal(sent(c(1e5, 7), usefile = TRUE), c("100000", "7"))
  # these used to be dropped along with any later ids
  expect_error(rids2pyint(c("1", NA, "3")), "missing")
  expect_error(rids2pyint(2^53), "exactly")
})

test_that("pandas2df in-memory conversion preserves int64 columns", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("numpy"))
  skip_if_not(reticulate::py_module_available("pandas"))

  np <- reticulate::import("numpy", convert = FALSE)
  pd <- reticulate::import("pandas", convert = FALSE)
  sids <- c("720575940625861628", "720575940621611957")
  df <- pd$DataFrame(list(
    id = np$array(sids, dtype = "int64"),
    uid = np$array(c("123", "456"), dtype = "uint64"),
    label = c("a", "b"),
    score = c(1.5, 2.5),
    ok = c(TRUE, FALSE)
  ))

  out <- pandas2df(df, use_arrow = FALSE)
  expect_s3_class(out, "data.frame", exact = TRUE)
  expect_true(bit64::is.integer64(out$id))
  expect_true(bit64::is.integer64(out$uid))
  expect_equal(as.character(out$id), sids)
  expect_equal(as.character(out$uid), c("123", "456"))
  expect_identical(out$label, c("a", "b"))
  expect_equal(out$score, c(1.5, 2.5))
  expect_identical(out$ok, c(TRUE, FALSE))
})

test_that("pandas2df in-memory conversion reads pandas Series explicitly", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("numpy"))
  skip_if_not(reticulate::py_module_available("pandas"))

  np <- reticulate::import("numpy", convert = FALSE)
  pd <- reticulate::import("pandas", convert = FALSE)
  sids <- c("720575940625861628", "720575940621611957")
  df <- pd$DataFrame(list(
    id = np$array(sids, dtype = "int64"),
    pt_position = list(c(1L, 2L, 3L), c(4L, 5L, 6L)),
    label = c("a", "b")
  ))
  series <- reticulate::py_get_item(df, "id")
  expect_s3_class(series, "pandas.core.series.Series")
  expect_equal(as.character(series$dtype), "int64")

  out <- pandas2df(df)
  expect_true(bit64::is.integer64(out$id))
  expect_equal(as.character(out$id), sids)
  expect_identical(out$pt_position, list(1:3, 4:6))
  expect_identical(out$label, c("a", "b"))
})

test_that("pandas2df patches nullable ids on a convert=TRUE frame (#246)", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("pandas"))

  # caveclient hands back frames carrying reticulate's convert flag, on which
  # $tolist() returns an R vector rather than a python object. That used to
  # abort the int64 rescue, leaving 64-bit ids overflowed to NA.
  reticulate::py_run_string("
import pandas as pd
pdf_convert_ids = pd.DataFrame({'pt_root_id': [720575940631797753]})
pdf_convert_ids['pt_root_id'] = pdf_convert_ids['pt_root_id'].astype('Int64')
")
  # reticulate warns while overflowing Int64 ids to NA; that is the case under test
  df <- suppressWarnings(reticulate::py_eval("pdf_convert_ids", convert = TRUE))
  skip_if_not(inherits(df, "python.builtin.object"))

  series <- reticulate::py_get_item(df, "pt_root_id")
  expect_equal(pandas_series_character_values(series), "720575940631797753")

  out <- pandas2df(df)
  expect_true(bit64::is.integer64(out$pt_root_id))
  expect_equal(as.character(out$pt_root_id), "720575940631797753")
})

test_that("pandas2df preserves 64-bit ids in a nullable Int64 column with NA", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("pandas"))

  # A nullable Int64/UInt64 column holding a missing value used to lose all
  # precision: pandas upcasts it to float64 before stringifying, so 64-bit ids
  # came back in scientific notation and the int64 rescue collapsed the whole
  # column to NA. Convert-agnostic, so this runs under convert=FALSE.
  reticulate::py_run_string("
import pandas as pd
pdf_na_ids = pd.DataFrame(
    {'pt_root_id': [720575940631797753, pd.NA, 80999991094644060]})
pdf_na_ids['pt_root_id'] = pdf_na_ids['pt_root_id'].astype('Int64')
")
  df <- reticulate::py_eval("pdf_na_ids", convert = FALSE)

  series <- reticulate::py_get_item(df, "pt_root_id")
  expect_equal(pandas_series_character_values(series),
               c("720575940631797753", NA, "80999991094644060"))

  out <- pandas2df(df)
  expect_true(bit64::is.integer64(out$pt_root_id))
  expect_equal(as.character(out$pt_root_id),
               c("720575940631797753", NA, "80999991094644060"))
})

test_that("pandas2df preserves ids with an NA on a convert=TRUE frame", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("pandas"))

  # Same missing-value case at the production input shape caveclient returns: a
  # frame carrying reticulate's convert flag. Skips where py_eval() fully
  # converts the frame to R rather than keeping it a python object.
  reticulate::py_run_string("
import pandas as pd
pdf_na_ids_ct = pd.DataFrame(
    {'pt_root_id': [720575940631797753, pd.NA, 80999991094644060]})
pdf_na_ids_ct['pt_root_id'] = pdf_na_ids_ct['pt_root_id'].astype('Int64')
")
  # reticulate warns while overflowing Int64 ids to NA; that is the case under test
  df <- suppressWarnings(reticulate::py_eval("pdf_na_ids_ct", convert = TRUE))
  skip_if_not(inherits(df, "python.builtin.object"))

  out <- pandas2df(df)
  expect_true(bit64::is.integer64(out$pt_root_id))
  expect_equal(as.character(out$pt_root_id),
               c("720575940631797753", NA, "80999991094644060"))
})

test_that("pandas2df flattens scalars but keeps list cells on a convert=TRUE frame", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("pandas"))

  # Object-dtype handling is only tested under convert=FALSE. A convert=TRUE
  # frame must still flatten a uniform-scalar object column (the L2-cache int
  # shape, values > 2^31) to an atomic vector, while leaving genuine
  # multi-select list cells as a list rather than capturing their "['AB']" repr.
  reticulate::py_run_string("
import pandas as pd
pdf_convert_obj = pd.DataFrame({
    'size_nm3': pd.Series([90040320, 3999835136], dtype='object'),
    'tags': pd.Series([['AB'], ['CD']], dtype='object'),
})
")
  df <- reticulate::py_eval("pdf_convert_obj", convert = TRUE)
  skip_if_not(inherits(df, "python.builtin.object"))

  out <- pandas2df(df)
  expect_equal(out$size_nm3, c(90040320, 3999835136))
  expect_identical(out$tags, list("AB", "CD"))
})

test_that("pandas2df in-memory conversion patches nullable ids and datetimes", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("pandas"))

  reticulate::py_run_string("
import pandas as pd
pdf_obj_ids = pd.DataFrame({
    'id': [6507536],
    'created': [pd.Timestamp('2021-06-23 19:55:36')],
    'pt_root_id': [720575940631797753],
    'pt_supervoxel_id': [80999991094644060],
    'pt_position': [[1, 2, 3]]
})
pdf_obj_ids['pt_root_id'] = pdf_obj_ids['pt_root_id'].astype('Int64')
pdf_obj_ids['pt_supervoxel_id'] = pdf_obj_ids['pt_supervoxel_id'].astype('Int64')
")
  df <- reticulate::py_eval("pdf_obj_ids", convert = FALSE)

  out <- pandas2df(df)
  expect_equal(out$id, 6507536)
  expect_s3_class(out$created, "POSIXct")
  expect_true(bit64::is.integer64(out$pt_root_id))
  expect_true(bit64::is.integer64(out$pt_supervoxel_id))
  expect_equal(as.character(out$pt_root_id), "720575940631797753")
  expect_equal(as.character(out$pt_supervoxel_id), "80999991094644060")
  expect_identical(out$pt_position, list(1:3))
})

test_that("tabify_coords works", {
  m=matrix(1:6, ncol=3, byrow = T)
  expect_equal(tabify_coords(m, FUN=I), c("1\t2\t3", "4\t5\t6"))
})

test_that('module_version works',{
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  expect_true(is.na(module_version('rhubarb')))
})

test_that("pandas2df can keep the pandas index as first column", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("pandas"))

  reticulate::py_run_string('import pandas as pd')
  pdd = reticulate::py_eval(
    paste0(
      "pd.DataFrame(",
      "{'size_nm3': [100, 200]}, ",
      "index=pd.Index([720575940600000004, 720575940600000005], name='l2_id'))"
    ),
    convert = FALSE
  )

  df = pandas2df(pdd, use_arrow = FALSE, keep_index = TRUE, tibble = TRUE)

  expect_equal(names(df)[1], "l2_id")
  expect_equal(as.character(df$l2_id),
               c("720575940600000004", "720575940600000005"))
  expect_equal(df$size_nm3, c(100, 200))
})

test_that("pandas2df keeps legacy data.frame index behaviour by default", {
  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  skip_if_not(reticulate::py_module_available("pandas"))

  reticulate::py_run_string('import pandas as pd')
  pdd = reticulate::py_eval(
    "pd.DataFrame({'x': [10, 20]}, index=pd.Index([101, 102], name='idx'))",
    convert = FALSE
  )

  df = pandas2df(pdd, use_arrow = FALSE)

  expect_s3_class(df, "data.frame", exact = TRUE)
  expect_equal(rownames(df), c("101", "102"))
  expect_equal(names(df), "x")
})

test_that("internet_ok works", {
  skip_if_offline()
  expect_true(internet_ok())
})

test_that("classify_object_values flattens uniform-scalar object columns", {
  # integer-shaped strings -> numeric, including values > 2^31 that would
  # overflow R int32 if naively converted per-cell (the L2 cache bug)
  expect_equal(
    fafbseg:::classify_object_values(c("90040320", "11301120", "3999835136")),
    c(90040320, 11301120, 3999835136)
  )
  # float-shaped strings -> numeric
  expect_equal(
    fafbseg:::classify_object_values(c("0.5", "-1.25", "1e3")),
    c(0.5, -1.25, 1000)
  )
  # NAs preserved
  expect_equal(
    fafbseg:::classify_object_values(c("1", NA, "3")),
    c(1, NA, 3)
  )
  # all-NA -> NA of unspecified type
  expect_true(all(is.na(fafbseg:::classify_object_values(c(NA_character_, NA_character_)))))
})

test_that("classify_object_values returns integer64 for ints beyond 2^53", {
  vals <- c("9007199254740993", "10")  # 2^53 + 1, just past double precision
  out  <- fafbseg:::classify_object_values(vals)
  expect_s3_class(out, "integer64")
  expect_equal(as.character(out), vals)
})

test_that("classify_object_values returns NULL on int64 overflow", {
  # ~10^20 overflows int64; safer to leave the column alone
  expect_null(fafbseg:::classify_object_values(c("123456789012345678901", "1")))
})

test_that("classify_object_values falls through to character on mixed content", {
  expect_equal(
    fafbseg:::classify_object_values(c("foo", "bar")),
    c("foo", "bar")
  )
})

test_that("py_to_r_if_needed leaves R objects alone (#246)", {
  expect_identical(py_to_r_if_needed(c("a", "b")), c("a", "b"))
  expect_identical(py_to_r_if_needed(list(1, 2)), list(1, 2))
  expect_null(py_to_r_if_needed(NULL))

  skip_if_not_installed('reticulate')
  skip_if_not(reticulate::py_available())
  py_list <- reticulate::r_to_py(list("a", "b"), convert = FALSE)
  expect_true(inherits(py_list, "python.builtin.object"))
  # reticulate simplifies a list of strings to a character vector on the way back
  expect_identical(py_to_r_if_needed(py_list), c("a", "b"))
})

test_that("py_module_ready does not start or download python", {
  withr::local_envvar(RETICULATE_USE_MANAGED_VENV=NA, RETICULATE_PYTHON=NA)
  download=character()
  has_env=FALSE
  local_mocked_bindings(
    py_available=function(...) FALSE,
    py_discover_config=function(required_module, ...) {
      download <<- c(download, Sys.getenv("RETICULATE_USE_MANAGED_VENV"))
      if(has_env) list(required_module_path="/path/to/module")
    },
    use_miniconda=function(...) stop("no such environment"),
    py_module_available=function(...) {
      if(!has_env) stop("python was started")
      TRUE
    },
    .package="reticulate"
  )
  expect_false(py_module_ready("caveclient"))
  expect_equal(unique(download), "no")
  # the setting only applies during the check
  expect_equal(Sys.getenv("RETICULATE_USE_MANAGED_VENV"), "")

  # a user who has asked for reticulate's own python still gets it
  withr::local_envvar(RETICULATE_USE_MANAGED_VENV="yes")
  download=character()
  expect_false(py_module_ready("caveclient"))
  expect_equal(unique(download), "yes")

  # fafbseg's own environment is only found once it has been chosen
  local_mocked_bindings(use_miniconda=function(...) has_env <<- TRUE,
                        .package="reticulate")
  expect_true(py_module_ready("caveclient"))
})

test_that("as_data_context() returns NULL and data_context objects unchanged", {
  expect_null(as_data_context(NULL))

  dc <- data_context$new()
  expect_identical(as_data_context(dc), dc)
})

test_that("as_data_context() wraps a connectors object in a data_context", {
  skip_if_not_installed("connector")
  skip_if_not_installed("arrow")

  sdtm_path <- withr::local_tempdir()
  arrow::write_parquet(
    data.frame(USUBJID = "01", AGE = 30),
    file.path(sdtm_path, "dm.parquet")
  )
  cnt <- connector::connectors(sdtm = connector::connector_fs(sdtm_path))

  dc <- as_data_context(cnt)

  expect_true(inherits(dc, "data_context"))
  expect_true(dc$has_variables("DM", c("USUBJID", "AGE"), "sdtm"))
})

test_that("as_data_context() rejects input that is not a connectors object", {
  expect_snapshot(as_data_context(list()), error = TRUE)
  expect_snapshot(as_data_context("_connector.yml"), error = TRUE)
})

test_that("as_data_context() asks to wrap a single connector in connectors()", {
  skip_if_not_installed("connector")

  single <- connector::connector_fs(withr::local_tempdir())

  expect_snapshot(as_data_context(single), error = TRUE)
})

test_that("as_data_context() asks to pick one config from nested_connectors", {
  skip_if_not_installed("connector")

  cnt <- connector::nested_connectors(
    study_a = connector::connectors(
      sdtm = connector::connector_fs(withr::local_tempdir())
    ),
    study_b = connector::connectors(
      sdtm = connector::connector_fs(withr::local_tempdir())
    )
  )

  expect_snapshot(as_data_context(cnt), error = TRUE)
})

# Needed tables only -----------------------------------------------------------

# A source that is not a ConnectorDBI, with its tables in memory. Counts the
# tables passed to tbl_cnt().
local_fake_source <- function(tables) {
  reads <- character(0)
  list(
    list_content_cnt = function() names(tables),
    tbl_cnt = function(name) {
      reads <<- c(reads, name)
      tables[[name]]
    },
    reads = function() reads
  )
}

test_that("data_context$new() reads only the needed tables", {
  source <- local_fake_source(list(
    dm = data.frame(USUBJID = "01", SEX = "F"),
    ae = data.frame(USUBJID = "01", AETERM = "X"),
    "dm.csv" = data.frame(USUBJID = "01")
  ))

  dc <- data_context$new(list(sdtm = source), tables = "DM")

  expect_equal(source$reads(), c("dm", "dm.csv"))
  expect_equal(names(dc$tables), "sdtm.DM")
})

test_that("data_context$new() without tables reads every table", {
  source <- local_fake_source(list(
    dm = data.frame(USUBJID = "01"),
    ae = data.frame(USUBJID = "01")
  ))

  dc <- data_context$new(list(sdtm = source))

  expect_equal(source$reads(), c("dm", "ae"))
  expect_setequal(names(dc$tables), c("sdtm.DM", "sdtm.AE"))
})

test_that("a table listed twice is read once", {
  source <- local_fake_source(list(dm = data.frame(USUBJID = "01")))
  source$list_content_cnt <- function() c("dm", "dm")

  data_context$new(list(sdtm = source), tables = "DM")

  expect_equal(source$reads(), "dm")
})

test_that("a connector_fs source reads only the needed files", {
  skip_if_not_installed("connector")
  skip_if_not_installed("arrow")

  sdtm_path <- withr::local_tempdir()
  for (name in c("dm", "ae", "lb")) {
    arrow::write_parquet(
      data.frame(USUBJID = "01"),
      file.path(sdtm_path, paste0(name, ".parquet"))
    )
  }
  cnt <- connector::connectors(sdtm = connector::connector_fs(sdtm_path))
  reads <- character(0)
  read_header <- dc_read_header
  local_mocked_bindings(dc_read_header = function(source, name) {
    reads <<- c(reads, name)
    read_header(source, name)
  })

  dc <- as_data_context(cnt, tables = c("DM", "LB"))

  expect_setequal(reads, c("dm.parquet", "lb.parquet"))
  expect_setequal(names(dc$tables), c("sdtm.DM", "sdtm.LB"))
})

test_that("a per-table read error is not swallowed", {
  source <- local_fake_source(list(dm = data.frame(USUBJID = "01")))
  source$tbl_cnt <- function(name) stop("permission denied")

  expect_error(
    data_context$new(list(sdtm = source), tables = "DM"),
    "permission denied"
  )
})

# Debug messages -----------------------------------------------------------------

test_that("a source with tables but none needed says so at debug level", {
  source <- local_fake_source(list(ae = data.frame(USUBJID = "01")))
  empty <- local_fake_source(list())
  withr::local_options(mighty.verbosity_level = "debug")

  messages <- capture_messages(
    data_context$new(list(sdtm = source, adam = empty), tables = "DM")
  )

  expect_match(
    messages,
    "sdtm: no needed tables (1 listed)",
    fixed = TRUE,
    all = FALSE
  )
  expect_false(any(grepl("No data in sdtm", messages, fixed = TRUE)))
  expect_match(messages, "No data in adam", fixed = TRUE, all = FALSE)
})

test_that("a data frame is not a valid data_context argument", {
  columns <- data.frame(
    datasource = "sdtm",
    table_name = "dm",
    column_name = "USUBJID"
  )
  expect_error(
    as_data_context(columns),
    "must be a <connectors> object"
  )
})

test_that("dc_connector_lists_columns() finds list_columns_cnt() in the installed connector", {
  skip_if_not_installed("connector")
  # Unmocked: a typo in the looked-up name would send every DBI source to the
  # slow per-table route without any test failing
  expect_identical(
    dc_connector_lists_columns(),
    exists(
      "list_columns_cnt",
      envir = asNamespace("connector"),
      inherits = FALSE
    )
  )
})

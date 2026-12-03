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

# Column list input -----------------------------------------------------------

column_list <- function(...) {
  data.frame(
    datasource = c("sdtm", "sdtm", "metadata"),
    table_name = c("dm", "dm", "mdvisit"),
    column_name = c("USUBJID", "AGE", "AVISITN"),
    ...
  )
}

test_that("as_data_context() builds a data_context from a column list", {
  dc <- as_data_context(column_list())

  expect_true(inherits(dc, "data_context"))
  expect_setequal(dc$get_datasource_names(), c("sdtm", "metadata"))
  expect_true(dc$has_variables("DM", c("USUBJID", "AGE"), "sdtm"))
  expect_true(dc$has_variables("MDVISIT", "AVISITN", "metadata"))
  expect_equal(nrow(dc$get_table_variables("DM", "sdtm")), 0)
})

test_that("a column list gives the same available columns as a connector", {
  skip_if_not_installed("connector")
  skip_if_not_installed("arrow")

  sdtm_path <- withr::local_tempdir()
  arrow::write_parquet(
    data.frame(USUBJID = "01", AGE = 30),
    file.path(sdtm_path, "dm.parquet")
  )
  cnt <- connector::connectors(sdtm = connector::connector_fs(sdtm_path))
  cols <- data.frame(
    datasource = "sdtm",
    table_name = "dm.parquet",
    column_name = c("USUBJID", "AGE")
  )

  expect_equal(
    determine_available_columns(as_data_context(cols)),
    determine_available_columns(as_data_context(cnt))
  )
})

test_that("a column list accepts upper-case headers, factors, tibbles and data.tables", {
  cols <- column_list(data_type = "string")
  names(cols) <- toupper(names(cols))
  cols$TABLE_NAME <- factor(cols$TABLE_NAME)

  for (x in list(
    cols,
    dplyr::as_tibble(cols),
    data.table::as.data.table(cols)
  )) {
    dc <- as_data_context(x)
    expect_true(dc$has_variables("DM", c("USUBJID", "AGE"), "sdtm"))
  }
})

test_that("a column list lower-cases datasource and drops duplicate rows", {
  cols <- column_list()
  cols$datasource <- toupper(cols$datasource)
  cols <- rbind(cols, cols)

  dc <- as_data_context(cols)

  expect_setequal(dc$get_datasource_names(), c("sdtm", "metadata"))
  expect_equal(names(dc$get_table_variables("DM", "sdtm")), c("USUBJID", "AGE"))
})

test_that("an empty column list gives an empty data_context", {
  dc <- as_data_context(column_list()[0, ])

  expect_length(dc$tables, 0)
  expect_equal(dc$get_datasource_names(), character(0))
})

test_that("a column list ignores rows with an unknown datasource, with a warning", {
  cols <- column_list()
  cols$datasource[[3]] <- "raw"
  # setup.R sets warn = 2, which turns the warning into an error inside a
  # snapshot test
  withr::local_options(warn = 1)

  expect_snapshot(dc <- as_data_context(cols))
  expect_equal(dc$get_datasource_names(), "sdtm")
  expect_null(dc$tables[["raw.MDVISIT"]])
})

test_that("invalid column lists give actionable errors", {
  expect_snapshot(as_data_context(column_list()[-1]), error = TRUE)
  expect_snapshot(as_data_context(column_list()[-3]), error = TRUE)

  not_character <- column_list()
  not_character$column_name <- 1:3
  expect_snapshot(as_data_context(not_character), error = TRUE)

  with_empty <- column_list()
  with_empty$table_name[[2]] <- NA
  with_empty$column_name[[3]] <- ""
  expect_snapshot(as_data_context(with_empty), error = TRUE)

  unknown_only <- column_list()
  unknown_only$datasource <- "my_catalog"
  expect_snapshot(as_data_context(unknown_only), error = TRUE)
})

test_that("data_context$new() rejects a connector and a column list together", {
  skip_if_not_installed("connector")

  cnt <- connector::connectors(
    sdtm = connector::connector_fs(withr::local_tempdir())
  )

  expect_snapshot(
    data_context$new(connector = cnt, columns = column_list()),
    error = TRUE
  )
})

test_that("a column list removes spaces around names", {
  cols <- data.frame(
    datasource = " sdtm",
    table_name = "dm ",
    column_name = c("USUBJID ", " SEX")
  )

  dc <- as_data_context(cols)

  expect_equal(names(dc$get_table_variables("DM", "sdtm")), c("USUBJID", "SEX"))
})

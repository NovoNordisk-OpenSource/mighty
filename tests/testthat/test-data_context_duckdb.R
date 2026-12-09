# The same data, read two ways: with connector::list_columns_cnt() (one
# information_schema query per source, the connector route) and one query per
# table (the per-table route, used with connector versions without
# list_columns_cnt()). Both must give mighty the same available columns and the
# same programs. Tests of the connector route skip when the installed connector
# has no list_columns_cnt().

# Load the parquet files written by setup_testdata() into one DuckDB file per
# datasource and return them as a connectors object.
local_duckdb_connectors <- function(data_path, env = parent.frame()) {
  load_source <- function(source) {
    cnt <- connector::connector_dbi(
      duckdb::duckdb(shared_home = FALSE),
      dbdir = file.path(data_path, paste0(source, ".duckdb"))
    )
    withr::defer(DBI::dbDisconnect(cnt$conn, shutdown = TRUE), envir = env)
    files <- list.files(
      file.path(data_path, source),
      pattern = "\\.parquet$",
      full.names = TRUE
    )
    for (file in files) {
      DBI::dbExecute(
        cnt$conn,
        paste0(
          "CREATE TABLE ",
          DBI::dbQuoteIdentifier(
            cnt$conn,
            tools::file_path_sans_ext(basename(file))
          ),
          " AS SELECT * FROM read_parquet(",
          DBI::dbQuoteString(cnt$conn, file),
          ")"
        )
      )
    }
    cnt
  }
  # connectors() deparses its arguments, so pass named variables, not do.call()
  sdtm <- load_source("sdtm")
  adam <- load_source("adam")
  metadata <- load_source("metadata")
  connector::connectors(sdtm = sdtm, adam = adam, metadata = metadata)
}

sort_available_columns <- function(x) {
  x <- x[order(x$domain_type, x$domain, x$column_name), ]
  rownames(x) <- NULL
  x
}

local_duckdb_testdata <- function(env = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("connector")
  skip_if_not_installed("DBI")
  # duckdb's dbplyr backend needs dbplyr 2.6.0; duckdb 1.5.6 has shared_home
  skip_if_not_installed("dbplyr", "2.6.0")
  skip_if_not_installed("duckdb", "1.5.6")

  trial_path <- withr::local_tempdir(.local_envir = env)
  # DM without SEX and AGEU, so some programs can't run. ADSL is in the adam
  # source, so its data columns are used when ADSL is written.
  setup_testdata(
    testdata = "pharmaverse",
    test_data_path = trial_path,
    sdtm_domains = c("dm", "sv"),
    adam_domains = c("adsl"),
    remove_cols = data.table(domain = c("dm", "dm"), columns = c("SEX", "AGEU"))
  )
  data_path <- file.path(trial_path, "data")
  # A metadata table in the metadata source, and the same table in the sdtm
  # source, where #128 says it must not count
  sv <- file.path(data_path, "sdtm", "sv.parquet")
  file.copy(sv, file.path(data_path, "metadata", "mdvisit.parquet"))
  file.copy(sv, file.path(data_path, "sdtm", "mdvisit.parquet"))

  cnt <- local_duckdb_connectors(data_path, env)
  # A table outside the default schema that the specifications don't need.
  # DuckDB lists it, but reading it by its bare name fails.
  DBI::dbExecute(cnt$sdtm$conn, "CREATE SCHEMA other")
  DBI::dbExecute(cnt$sdtm$conn, "CREATE TABLE other.ae AS SELECT 1 AS AESEQ")

  list(trial_path = trial_path, cnt = cnt)
}

# Count the per-table reads
local_count_reads <- function(env = parent.frame()) {
  counts <- new.env()
  counts$reads <- character(0)
  read_header <- dc_read_header
  local_mocked_bindings(
    dc_read_header = function(source, name) {
      counts$reads <- c(counts$reads, name)
      read_header(source, name)
    },
    .env = env
  )
  counts
}

adsl_sex_filter_yml <- "
id: ADSL
label: Subject Level Analysis Dataset
class: SUBJECT LEVEL ANALYSIS DATASET
structure: One record per subject
keys: [USUBJID]
population:
  base:
    - domain: DM
      depends:
        - SEX
      filter: '!is.na(SEX)'
  global:
    - filter: NA
      depends:
        - NA

columns:
  - id: STUDYID
  - id: USUBJID
  - id: SEX
  - id: AGE
  - id: AGEU

"

test_that("generate_adam_code gives the same programs on the connector route as on the per-table route", {
  testdata <- local_duckdb_testdata()
  trial_path <- testdata$trial_path
  cnt <- testdata$cnt
  mighty_yml_content <- readLines(test_path("fixtures", "_mighty_sdtm.yml")) |>
    paste(collapse = "\n")
  ui_data <- setup_study_dir(list(
    "adsl" = adsl_sex_filter_yml,
    "_mighty" = mighty_yml_content
  ))
  generate <- function() {
    generate_adam_code(
      adam_specifications = ui_data,
      path_connector_config = get_connector_config_path(trial_path),
      check_cross_domain_adam_dependencies = TRUE,
      data_context = cnt
    )
  }

  local_connector_route()
  counts <- local_count_reads()
  via_connector <- generate()
  # mighty reads nothing itself
  expect_length(counts$reads, 0)

  local_per_table_route()
  via_tables <- generate()
  # sdtm (DM) and adam (ADSL); the metadata source has no needed table. The
  # unneeded table in the other schema is never read.
  expect_setequal(counts$reads, c("dm", "adsl"))

  expect_identical(
    via_connector$executable_programs,
    via_tables$executable_programs
  )
  # SEX is missing, so the filter is commented out in both
  expect_true(grepl(
    "Filter cannot be applied",
    via_connector$executable_programs
  ))
})

test_that("a table in two schemas gets the columns of the default schema", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  DBI::dbExecute(cnt$sdtm$conn, "CREATE TABLE other.dm AS SELECT 1 AS OTHERCOL")

  local_connector_route()
  via_connector <- data_context$new(cnt, tables = "DM")$get_table_variables(
    "DM"
  )
  local_per_table_route()
  via_tables <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")

  expect_equal(names(via_connector), names(via_tables))
  expect_false("OTHERCOL" %in% names(via_connector))
})

test_that("a same-named table in another attached database is ignored", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  # DuckDB's information_schema shows every attached database. dbListTables()
  # then lists dm twice; the listing is deduplicated.
  DBI::dbExecute(cnt$sdtm$conn, "ATTACH ':memory:' AS other_db")
  DBI::dbExecute(
    cnt$sdtm$conn,
    "CREATE TABLE other_db.main.dm AS SELECT 1 AS OTHERCOL"
  )

  local_connector_route()
  expect_equal(
    dc_source_columns(cnt$sdtm, "sdtm", "DM")$route,
    "connector::list_columns_cnt()"
  )
  via_connector <- data_context$new(cnt, tables = "DM")$get_table_variables(
    "DM"
  )
  local_per_table_route()
  via_tables <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")

  expect_equal(names(via_connector), names(via_tables))
  expect_false("OTHERCOL" %in% names(via_connector))
})

test_that("a needed table outside the default schema errors as before", {
  testdata <- local_duckdb_testdata()
  local_per_table_route()

  expect_error(data_context$new(testdata$cnt, tables = "AE"))
})

test_that("the route is shown at debug level only", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  local_per_table_route()

  withr::local_options(mighty.verbosity_level = "verbose")
  expect_silent(data_context$new(cnt, tables = "DM"))

  withr::local_options(mighty.verbosity_level = "debug")
  messages <- capture_messages(data_context$new(cnt, tables = "DM"))
  expect_match(
    messages,
    "sdtm: per-table \\(connector < 1\\.2\\.0\\), 1 table, [0-9.]+ s",
    all = FALSE
  )
})

# connector::list_columns_cnt() route -----------------------------------------

# The table names and the column names of each table
data_context_columns <- function(dc) {
  lapply(dc$tables, \(table) names(table$variables))
}

test_that("the connector route gives the same data_context as the per-table route", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  tables <- c("DM", "SV", "MDVISIT", "ADSL")
  build <- function() data_context$new(cnt, tables = tables)

  via_tables <- local({
    local_per_table_route()
    build()
  })
  local_connector_route()
  counts <- local_count_reads()
  via_connector <- build()

  # mighty reads nothing itself
  expect_length(counts$reads, 0)
  expect_equal(
    data_context_columns(via_connector),
    data_context_columns(via_tables)
  )
  available <- determine_available_columns(via_connector)
  expect_equal(
    sort_available_columns(available),
    sort_available_columns(determine_available_columns(via_tables))
  )
  # The comparison is not trivial: the removed columns are absent, the
  # metadata table counts, and its copy in the wrong source does not
  dm_cols <- available$column_name[available$domain == "DM"]
  expect_true("USUBJID" %in% dm_cols)
  expect_false(any(c("SEX", "AGEU") %in% dm_cols))
  expect_setequal(
    unique(available$domain_type[available$domain == "MDVISIT"]),
    "metadata"
  )
  expect_true("ADSL" %in% available$domain)
})

test_that("the connector route shows its name at debug level", {
  testdata <- local_duckdb_testdata()
  local_connector_route()
  withr::local_options(mighty.verbosity_level = "debug")

  messages <- capture_messages(data_context$new(testdata$cnt, tables = "DM"))

  expect_match(
    messages,
    "sdtm: connector::list_columns_cnt(), 1 table",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("on the connector route, a needed table outside the default schema errors", {
  testdata <- local_duckdb_testdata()
  local_connector_route()

  expect_error(data_context$new(testdata$cnt, tables = "AE"))
})

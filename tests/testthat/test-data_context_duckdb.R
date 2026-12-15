# The same data, read two ways: with one information_schema query per source
# (the catalog route) and one query per table (the per-table route). Both must
# give mighty the same available columns and the same programs.

# Load the parquet files written by setup_testdata() into one DuckDB file per
# datasource and return them as a connectors object.
local_duckdb_connectors <- function(data_path, env = parent.frame()) {
  # duckdb >= 1.5.6 prints a message about its home directory unless
  # `shared_home` is given; older versions don't have the argument
  new_driver <- function() {
    if ("shared_home" %in% names(formals(duckdb::duckdb))) {
      duckdb::duckdb(shared_home = FALSE)
    } else {
      duckdb::duckdb()
    }
  }
  load_source <- function(source) {
    cnt <- connector::connector_dbi(
      new_driver(),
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
  skip_if_not_installed("dbplyr")
  skip_if_not_installed("duckdb")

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

# Count the information_schema queries and the per-table reads
local_count_queries <- function(env = parent.frame()) {
  counts <- new.env()
  counts$catalog <- 0
  counts$reads <- character(0)
  query <- dc_query
  read_header <- dc_read_header
  local_mocked_bindings(
    dc_query = function(conn, sql) {
      if (grepl("information_schema", sql, fixed = TRUE)) {
        counts$catalog <- counts$catalog + 1
      }
      query(conn, sql)
    },
    dc_read_header = function(source, name) {
      counts$reads <- c(counts$reads, name)
      read_header(source, name)
    },
    .env = env
  )
  counts
}

# The per-table route for every source, as before #130
local_per_table_route <- function(env = parent.frame()) {
  local_mocked_bindings(dc_default_schema = function(conn) NULL, .env = env)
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

test_that("the catalog route gives the same available columns as the per-table route, in one query per source", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  tables <- c("DM", "SV", "MDVISIT", "ADSL")

  counts <- local_count_queries()
  via_catalog <- determine_available_columns(data_context$new(
    cnt,
    tables = tables
  ))
  expect_equal(counts$catalog, 3)
  expect_length(counts$reads, 0)

  local_per_table_route()
  via_tables <- determine_available_columns(data_context$new(
    cnt,
    tables = tables
  ))

  expect_equal(
    sort_available_columns(via_catalog),
    sort_available_columns(via_tables)
  )
  # The comparison is not trivial: the removed columns are absent, the
  # metadata table counts, and its copy in the wrong source does not
  dm_cols <- via_catalog$column_name[via_catalog$domain == "DM"]
  expect_true("USUBJID" %in% dm_cols)
  expect_false(any(c("SEX", "AGEU") %in% dm_cols))
  expect_setequal(
    unique(via_catalog$domain_type[via_catalog$domain == "MDVISIT"]),
    "metadata"
  )
  expect_true("ADSL" %in% via_catalog$domain)
})

test_that("generate_adam_code gives the same programs on the catalog route as on the per-table route", {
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

  counts <- local_count_queries()
  via_catalog <- generate()
  # sdtm (DM) and adam (ADSL); the metadata source has no needed table. The
  # unneeded table in the other schema is never read.
  expect_equal(counts$catalog, 2)
  expect_length(counts$reads, 0)

  local_per_table_route()
  via_tables <- generate()
  expect_setequal(counts$reads, c("dm", "adsl"))

  expect_identical(
    via_catalog$executable_programs,
    via_tables$executable_programs
  )
  # SEX is missing, so the filter is commented out in both
  expect_true(grepl(
    "Filter cannot be applied",
    via_catalog$executable_programs
  ))
})

test_that("a failing catalog query falls back to the per-table route", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  query <- dc_query
  local_mocked_bindings(dc_query = function(conn, sql) {
    if (grepl("information_schema", sql, fixed = TRUE)) {
      stop("no access to information_schema")
    }
    query(conn, sql)
  })

  failing <- dc_source_columns(cnt$sdtm, "sdtm", c("DM", "SV"))
  expect_equal(failing$route, "per-table (catalog query failed)")
  via_fallback <- determine_available_columns(
    data_context$new(cnt, tables = c("DM", "SV"))
  )

  local_per_table_route()
  via_tables <- determine_available_columns(
    data_context$new(cnt, tables = c("DM", "SV"))
  )
  expect_equal(via_fallback, via_tables)
})

test_that("a needed table missing from the catalog is read on its own", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  query <- dc_query
  local_mocked_bindings(dc_query = function(conn, sql) {
    x <- query(conn, sql)
    if (grepl("information_schema", sql, fixed = TRUE)) {
      x <- x[x$table_name != "sv", , drop = FALSE]
    }
    x
  })
  counts <- local_count_queries()

  result <- dc_source_columns(cnt$sdtm, "sdtm", c("DM", "SV"))
  expect_equal(result$route, "catalog query + per-table for 1 table")
  expect_equal(counts$reads, "sv")
  via_catalog <- determine_available_columns(
    data_context$new(cnt, tables = c("DM", "SV"))
  )

  local_per_table_route()
  via_tables <- determine_available_columns(
    data_context$new(cnt, tables = c("DM", "SV"))
  )
  expect_equal(
    sort_available_columns(via_catalog),
    sort_available_columns(via_tables)
  )
})

test_that("a table in two schemas gets the columns of the default schema", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  DBI::dbExecute(cnt$sdtm$conn, "CREATE TABLE other.dm AS SELECT 1 AS OTHERCOL")

  via_catalog <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")
  local_per_table_route()
  via_tables <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")

  expect_equal(names(via_catalog), names(via_tables))
  expect_false("OTHERCOL" %in% names(via_catalog))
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

  expect_equal(
    dc_source_columns(cnt$sdtm, "sdtm", "DM")$route,
    "catalog query"
  )
  via_catalog <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")
  local_per_table_route()
  via_tables <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")

  expect_equal(names(via_catalog), names(via_tables))
  expect_false("OTHERCOL" %in% names(via_catalog))
})

test_that("a temporary table shadows a table of the same name", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  DBI::dbExecute(cnt$sdtm$conn, "CREATE TEMP TABLE dm AS SELECT 1 AS TEMPCOL")
  counts <- local_count_queries()

  # An unqualified read returns the temporary table, so the catalog leaves dm
  # to the per-table read
  result <- dc_source_columns(cnt$sdtm, "sdtm", c("DM", "SV"))
  expect_equal(result$route, "catalog query + per-table for 1 table")
  expect_equal(counts$reads, "dm")
  via_catalog <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")
  expect_equal(names(via_catalog), "TEMPCOL")

  local_per_table_route()
  via_tables <- data_context$new(cnt, tables = "DM")$get_table_variables("DM")
  expect_equal(names(via_catalog), names(via_tables))
})

test_that("without catalog and schema fields table names match exactly", {
  testdata <- local_duckdb_testdata()
  sdtm <- testdata$cnt$sdtm

  expect_equal(
    dc_catalog_columns(sdtm, "dm")$column_name,
    names(dc_read_header(sdtm, "dm"))
  )
  # Not in the catalog with this spelling
  expect_equal(nrow(dc_catalog_columns(sdtm, "DM")), 0)
})

test_that("a needed table outside the default schema errors as before", {
  testdata <- local_duckdb_testdata()

  expect_error(data_context$new(testdata$cnt, tables = "AE"))
})

test_that("the canary warns about a mismatch and reads the source table by table", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  query <- dc_query
  local_mocked_bindings(dc_query = function(conn, sql) {
    x <- query(conn, sql)
    if (grepl("information_schema", sql, fixed = TRUE)) {
      x <- x[x$column_name != "USUBJID", , drop = FALSE]
    }
    x
  })
  withr::local_options(mighty.data_context_canary = TRUE)
  # setup.R sets warn = 2, which turns the warning into an error inside a
  # snapshot test
  withr::local_options(warn = 1)

  expect_snapshot(result <- dc_source_columns(cnt$sdtm, "sdtm", "DM"))
  expect_equal(result$route, "per-table (canary mismatch)")
  expect_true("USUBJID" %in% names(result$headers$dm))
})

test_that("a failing canary read warns and keeps the catalog result", {
  testdata <- local_duckdb_testdata()
  local_mocked_bindings(dc_read_header = function(source, table) {
    stop("[INSUFFICIENT_PERMISSIONS] no SELECT on ", table)
  })
  withr::local_options(mighty.data_context_canary = TRUE)
  # setup.R sets warn = 2, which turns the warning into an error inside a
  # snapshot test
  withr::local_options(warn = 1)

  expect_snapshot(
    result <- dc_source_columns(testdata$cnt$sdtm, "sdtm", c("DM", "SV"))
  )
  expect_equal(result$route, "catalog query")
  expect_setequal(unique(result$columns$table_name), c("dm", "sv"))
})

test_that("the canary is off by default", {
  testdata <- local_duckdb_testdata()
  counts <- local_count_queries()

  result <- dc_source_columns(testdata$cnt$sdtm, "sdtm", c("DM", "SV"))

  expect_equal(result$route, "catalog query")
  expect_length(counts$reads, 0)
})

test_that("the canary is silent when the names match", {
  testdata <- local_duckdb_testdata()
  withr::local_options(mighty.data_context_canary = TRUE)
  counts <- local_count_queries()

  expect_no_warning(
    result <- dc_source_columns(testdata$cnt$sdtm, "sdtm", c("DM", "SV"))
  )
  expect_equal(result$route, "catalog query")
  expect_length(counts$reads, 1)
})

test_that("the route is shown at debug level only", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt

  withr::local_options(mighty.verbosity_level = "verbose")
  expect_silent(data_context$new(cnt, tables = "DM"))

  withr::local_options(mighty.verbosity_level = "debug")
  messages <- capture_messages(data_context$new(cnt, tables = "DM"))
  expect_match(
    messages,
    "sdtm: catalog query, 1 table, [0-9.]+ s",
    all = FALSE
  )
})

test_that("catalog and schema fields (connector.databricks) set the catalog route's scope", {
  testdata <- local_duckdb_testdata()
  sdtm <- testdata$cnt$sdtm
  # Stands in for a connector.databricks table connector: a ConnectorDBI with
  # catalog and schema fields
  databricks_like <- structure(
    list(
      conn = sdtm$conn,
      catalog = "my catalog",
      schema = "SDTM",
      list_content_cnt = function() sdtm$list_content_cnt(),
      tbl_cnt = function(name) sdtm$tbl_cnt(name)
    ),
    class = c("ConnectorDBI", "Connector")
  )
  # DuckDB has no <catalog>.information_schema, so return what Databricks
  # would (lower-case headers there; upper case here, as on MySQL)
  sql <- character(0)
  local_mocked_bindings(dc_query = function(conn, x) {
    sql <<- c(sql, x)
    data.frame(
      TABLE_SCHEMA = "sdtm",
      TABLE_NAME = "dm",
      COLUMN_NAME = c("USUBJID", "STUDYID"),
      ORDINAL_POSITION = c(2, 1)
    )
  })

  expect_equal(
    dc_catalog_scope(databricks_like),
    list(
      catalog = "my catalog",
      table_catalog = NULL,
      schemas = "SDTM",
      ignore_case = TRUE
    )
  )
  result <- dc_source_columns(databricks_like, "sdtm", "DM")

  expect_equal(result$route, "catalog query")
  expect_length(sql, 1)
  reference <- DBI::dbQuoteIdentifier(
    sdtm$conn,
    DBI::Id(
      catalog = "my catalog",
      schema = "information_schema",
      table = "columns"
    )
  )
  expect_match(sql, paste0("FROM ", reference, " WHERE"), fixed = TRUE)
  # The schema field is "SDTM" and the catalog stores "sdtm": schema and table
  # names are lower-cased, so either way the rows are kept
  expect_match(sql, "table_schema IN ('sdtm')", fixed = TRUE)
  expect_match(sql, "table_name IN ('dm')", fixed = TRUE)
  # LOWER() on the columns makes Databricks scan the whole catalog
  expect_no_match(sql, "LOWER(", fixed = TRUE)
  expect_equal(result$columns$column_name, c("STUDYID", "USUBJID"))
})

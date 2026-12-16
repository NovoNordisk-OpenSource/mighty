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

test_that("dc_default_schema knows Postgres and MySQL/MariaDB, and nothing else", {
  local_mocked_bindings(dc_query = function(conn, sql) {
    # true: the search path includes pg_temp, so temporary tables shadow
    # permanent ones as in an unqualified read
    if (grepl("current_schemas(true)", sql, fixed = TRUE)) {
      data.frame(name = c("sdtm", "public"))
    } else {
      data.frame(db = "sdtm")
    }
  })
  pq <- structure(list(), class = "PqConnection")
  mariadb <- structure(list(), class = "MariaDBConnection")
  mysql <- structure(list(), class = "MySQLConnection")
  odbc <- structure(list(), class = "Microsoft SQL Server")

  expect_equal(dc_default_schema(pq)$schemas, c("sdtm", "public"))
  expect_equal(dc_default_schema(mariadb)$schemas, "sdtm")
  expect_equal(dc_default_schema(mysql)$schemas, "sdtm")
  expect_null(dc_default_schema(odbc))
})

test_that("a MySQL connection without a database has no default schema", {
  local_mocked_bindings(dc_query = function(conn, sql) data.frame(db = NA))
  mysql <- structure(list(), class = "MySQLConnection")

  expect_length(dc_default_schema(mysql)$schemas, 0)
})

# Catalog route without a database -------------------------------------------

# A ConnectorDBI whose connection only quotes (DBI::ANSI()). Tests mock
# dc_default_schema() and dc_query().
local_fake_dbi_source <- function(listed) {
  structure(
    list(
      conn = DBI::ANSI(),
      list_content_cnt = function() listed,
      tbl_cnt = function(name) stop("unexpected read of ", name)
    ),
    class = c("ConnectorDBI", "Connector")
  )
}

test_that("a table in several schemas on the search path gets the first schema's columns", {
  source <- local_fake_dbi_source(c("dm", "ae"))
  local_mocked_bindings(
    # Postgres-like: the search path in order
    dc_default_schema = function(conn) {
      list(
        catalog = NULL,
        table_catalog = NULL,
        schemas = c("analysis", "public")
      )
    },
    dc_query = function(conn, sql) {
      data.frame(
        table_schema = c("public", "analysis", "analysis", "public"),
        table_name = c("dm", "dm", "dm", "ae"),
        column_name = c("SEX", "USUBJID", "AGE", "AETERM"),
        ordinal_position = c(1, 1, 2, 1)
      )
    }
  )

  result <- dc_source_columns(source, "sdtm", c("DM", "AE"))

  expect_equal(result$route, "catalog query")
  expect_equal(
    result$columns$column_name[result$columns$table_name == "dm"],
    c("USUBJID", "AGE")
  )
  # A table in one schema only keeps its columns
  expect_equal(
    result$columns$column_name[result$columns$table_name == "ae"],
    "AETERM"
  )
})

test_that("more than 500 needed tables are queried in chunks of 500", {
  listed <- sprintf("t%03d", 1:501)
  source <- local_fake_dbi_source(listed)
  sql <- character(0)
  local_mocked_bindings(
    dc_default_schema = function(conn) {
      list(catalog = NULL, table_catalog = NULL, schemas = "main")
    },
    dc_query = function(conn, x) {
      sql <<- c(sql, x)
      tables <- regmatches(x, gregexpr("t[0-9]{3}", x))[[1]]
      data.frame(
        table_schema = "main",
        table_name = tables,
        column_name = "USUBJID",
        ordinal_position = 1
      )
    }
  )

  result <- dc_source_columns(source, "sdtm", toupper(listed))

  expect_length(sql, 2)
  expect_match(sql[[1]], "'t500')", fixed = TRUE)
  expect_match(sql[[2]], "table_name IN ('t501')", fixed = TRUE)
  expect_equal(result$route, "catalog query")
  expect_setequal(result$columns$table_name, listed)
  expect_equal(nrow(result$columns), 501)
})

test_that("catalog rows from a schema outside the search path are dropped", {
  source <- local_fake_dbi_source("dm")
  local_mocked_bindings(
    dc_default_schema = function(conn) {
      list(catalog = NULL, table_catalog = NULL, schemas = "main")
    },
    dc_query = function(conn, sql) {
      data.frame(
        table_schema = c("other", "main", "main"),
        table_name = "dm",
        column_name = c("X", "USUBJID", "AGE"),
        ordinal_position = c(1, 1, 2)
      )
    }
  )

  expect_equal(
    dc_catalog_columns(source, "dm"),
    data.frame(table_name = c("dm", "dm"), column_name = c("USUBJID", "AGE"))
  )
})

test_that("a catalog with none of the tables sends them to the per-table read", {
  source <- local_fake_dbi_source("dm")
  local_mocked_bindings(
    dc_default_schema = function(conn) {
      list(catalog = NULL, table_catalog = NULL, schemas = "main")
    },
    dc_query = function(conn, sql) {
      data.frame(
        table_schema = character(0),
        table_name = character(0),
        column_name = character(0),
        ordinal_position = numeric(0)
      )
    }
  )

  expect_equal(nrow(dc_catalog_columns(source, "dm")), 0)
  # The fake source errors on any read: the catalog found nothing, so dm is read
  expect_error(
    dc_source_columns(source, "sdtm", "DM"),
    "unexpected read of dm"
  )
})

test_that("catalog and schema fields match table names ignoring case", {
  source <- local_fake_dbi_source(c("DM", "ae"))
  source$catalog <- "main"
  source$schema <- "sdtm"
  # Unity Catalog stores table names in lower case
  sql <- character(0)
  local_mocked_bindings(dc_query = function(conn, x) {
    sql <<- c(sql, x)
    data.frame(
      table_schema = "sdtm",
      table_name = c("ae", "dm", "dm"),
      column_name = c("AETERM", "USUBJID", "STUDYID"),
      ordinal_position = c(1, 2, 1)
    )
  })

  # Each table under the name it was listed with, in listing order
  expect_equal(
    dc_catalog_columns(source, c("DM", "ae")),
    data.frame(
      table_name = c("DM", "DM", "ae"),
      column_name = c("STUDYID", "USUBJID", "AETERM")
    )
  )
  expect_length(sql, 1)
  expect_match(sql, "table_name IN ('dm', 'ae')", fixed = TRUE)
  # LOWER() on the columns makes Databricks scan the whole catalog
  expect_no_match(sql, "LOWER(", fixed = TRUE)

  result <- dc_source_columns(source, "sdtm", c("DM", "AE"))
  expect_equal(result$route, "catalog query")
})

test_that("two spellings of one table are queried once and both get the columns", {
  source <- local_fake_dbi_source(c("ADSL", "adsl"))
  source$catalog <- "main"
  source$schema <- "adam"
  sql <- character(0)
  local_mocked_bindings(dc_query = function(conn, x) {
    sql <<- c(sql, x)
    data.frame(
      table_schema = "adam",
      table_name = "adsl",
      column_name = "USUBJID",
      ordinal_position = 1
    )
  })

  expect_equal(
    dc_catalog_columns(source, c("ADSL", "adsl")),
    data.frame(table_name = c("ADSL", "adsl"), column_name = "USUBJID")
  )
  expect_match(sql, "table_name IN ('adsl')", fixed = TRUE)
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

test_that("a failing catalog query says so at debug level and reads the tables", {
  source <- local_fake_dbi_source("dm")
  source$catalog <- "main"
  source$schema <- "sdtm"
  source$tbl_cnt <- function(name) data.frame(USUBJID = character(0))
  local_mocked_bindings(dc_query = function(conn, x) {
    stop("no information_schema")
  })
  withr::local_options(mighty.verbosity_level = "debug")

  messages <- capture_messages(
    result <- dc_source_columns(source, "sdtm", "DM")
  )

  expect_equal(result$route, "per-table (catalog query failed)")
  expect_match(
    messages,
    "sdtm: catalog query failed, reading tables one by one: no information_schema",
    fixed = TRUE,
    all = FALSE
  )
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

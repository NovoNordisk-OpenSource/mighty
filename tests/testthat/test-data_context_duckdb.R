# The same data, read two ways: through connector_dbi() (one query per table)
# and as a column list from information_schema (one query per source). Both
# must give mighty the same available columns and the same programs.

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

# One information_schema query per datasource, as a user would run it.
information_schema_columns <- function(cnt) {
  cols <- lapply(names(cnt), function(source) {
    x <- DBI::dbGetQuery(
      cnt[[source]]$conn,
      "SELECT table_name, column_name
       FROM information_schema.columns
       WHERE table_schema = 'main'
       ORDER BY table_name, ordinal_position"
    )
    x$datasource <- rep(source, nrow(x))
    x
  })
  do.call(rbind, cols)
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
  # DM without SEX and AGEU, so some programs can't run
  setup_testdata(
    testdata = "pharmaverse",
    test_data_path = trial_path,
    sdtm_domains = c("dm", "sv"),
    remove_cols = data.table(domain = c("dm", "dm"), columns = c("SEX", "AGEU"))
  )
  data_path <- file.path(trial_path, "data")
  # A metadata table in the metadata source, and the same table in the sdtm
  # source, where #128 says it must not count
  sv <- file.path(data_path, "sdtm", "sv.parquet")
  file.copy(sv, file.path(data_path, "metadata", "mdvisit.parquet"))
  file.copy(sv, file.path(data_path, "sdtm", "mdvisit.parquet"))

  list(trial_path = trial_path, cnt = local_duckdb_connectors(data_path, env))
}

test_that("a column list from information_schema gives the same available columns as the connector", {
  testdata <- local_duckdb_testdata()
  cnt <- testdata$cnt
  cols <- information_schema_columns(cnt)

  via_connector <- determine_available_columns(data_context$new(cnt))
  via_columns <- determine_available_columns(as_data_context(cols))

  expect_equal(
    sort_available_columns(via_columns),
    sort_available_columns(via_connector)
  )

  # The comparison is not trivial: the removed columns are absent, the
  # metadata table counts, and its copy in the wrong source does not
  dm_cols <- via_connector$column_name[via_connector$domain == "DM"]
  expect_true("USUBJID" %in% dm_cols)
  expect_false(any(c("SEX", "AGEU") %in% dm_cols))
  expect_setequal(
    unique(via_connector$domain_type[via_connector$domain == "MDVISIT"]),
    "metadata"
  )
})

test_that("a column list from information_schema gives the same programs as the connector", {
  testdata <- local_duckdb_testdata()
  trial_path <- testdata$trial_path
  cnt <- testdata$cnt
  cols <- information_schema_columns(cnt)

  yml <- "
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
  mighty_yml_content <- readLines(test_path("fixtures", "_mighty_sdtm.yml")) |>
    paste(collapse = "\n")
  ui_data <- setup_study_dir(list("adsl" = yml, "_mighty" = mighty_yml_content))
  generate <- function(data_context) {
    generate_adam_code(
      adam_specifications = ui_data,
      path_connector_config = get_connector_config_path(trial_path),
      check_cross_domain_adam_dependencies = TRUE,
      data_context = data_context
    )
  }

  via_connector <- generate(cnt)
  via_columns <- generate(cols)

  expect_identical(
    via_columns$executable_programs,
    via_connector$executable_programs
  )
  # SEX is missing, so the filter is commented out in both
  expect_true(grepl(
    "Filter cannot be applied",
    via_columns$executable_programs
  ))
})

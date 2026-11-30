test_that("!expr path produces correct connector path expression", {
  result <- params_read_data_code(
    payload = c("DM.USUBJID"),
    domain = "ADAE",
    path_connector_config = '!expr here::here("_connector.yml")'
  )

  expect_equal(
    result$connector_path_expr,
    'here::here("_connector.yml")'
  )
})

test_that("make_connector_path_expr() returns quoted path for plain paths", {
  expect_equal(
    make_connector_path_expr("some/relative/path"),
    '"some/relative/path"'
  )
})

test_that("make_connector_path_expr() normalizes backslashes to forward slashes", {
  expect_equal(
    make_connector_path_expr("C:\\Users\\trial"),
    '"C:/Users/trial"'
  )
})

test_that("make_connector_path_expr() errors on empty string path", {
  expect_error(
    make_connector_path_expr(""),
    "path_connector_config"
  )
})

test_that("prepare_domain_data returns keep_vars as character vector", {
  result <- params_read_data_code(
    payload = c("DM.USUBJID", "DM.AGE", "DM.SEX"),
    domain = "ADAE",
    path_connector_config = "path/to/config"
  )

  expect_length(result$domains, 1)
  expect_equal(result$domains[[1]]$domain_name, "DM")
  expect_equal(result$domains[[1]]$keep_vars, c("AGE", "SEX", "USUBJID"))
})

local_available_data <- function(domain, datasource) {
  data.frame(
    column_name = "X",
    domain = domain,
    domain_type = NA_character_,
    datasource = datasource
  )
}

read_data_types <- function(
  payload,
  available_data = NULL,
  study_domains = NULL,
  domain = "ADLB"
) {
  result <- params_read_data_code(
    payload = payload,
    domain = domain,
    path_connector_config = "_connector.yml",
    available_data = available_data,
    study_domains = study_domains
  )
  purrr::map_chr(result$domains, "data_type") |>
    stats::setNames(purrr::map_chr(result$domains, "domain_name"))
}

test_that("without a data context, the source is named by the domain type", {
  expect_equal(
    read_data_types(c("LB.LBTESTCD", "MDPARAM.PARAMCD", "ADSL.AGE")),
    c(LB = "sdtm", MDPARAM = "metadata", ADSL = "adam")
  )
})

test_that("tables are read from the source they were found in", {
  # The connector config does not decide the type: here SDTM and metadata
  # sources are swapped, and an SDTM table sits in a source called `raw`
  available <- local_available_data(
    domain = c("MDPARAM", "LB", "DM"),
    datasource = c("sdtm", "metadata", "raw")
  )

  expect_equal(
    read_data_types(c("MDPARAM.PARAMCD", "LB.LBTESTCD", "DM.AGE"), available),
    c(MDPARAM = "sdtm", LB = "metadata", DM = "raw")
  )
})

test_that("tables not in the data context fall back to the source named by their type", {
  available <- local_available_data(domain = "LB", datasource = "raw")

  expect_equal(
    read_data_types("MDPARAM.PARAMCD", available),
    c(MDPARAM = "metadata")
  )
})

test_that("domains built by the study are read from the adam source", {
  # ADSL is written to `cnt$adam` by the generated programs, so an old copy in
  # another source must not be read
  available <- local_available_data(
    domain = c("ADSL", "ADSL"),
    datasource = c("old_adam", NA_character_)
  )

  expect_equal(
    read_data_types("ADSL.AGE", available, study_domains = c("ADSL", "ADLB")),
    c(ADSL = "adam")
  )
  expect_equal(
    read_data_types(
      "ADSL.AGE",
      available,
      study_domains = "ADSL",
      domain = "ADSL"
    ),
    c(ADSL = "adam")
  )
})

test_that("a table in several sources prefers the source named by its type, then the first", {
  expect_equal(
    read_data_types(
      "MDPARAM.PARAMCD",
      local_available_data(c("MDPARAM", "MDPARAM"), c("sdtm", "metadata"))
    ),
    c(MDPARAM = "metadata")
  )
  expect_equal(
    read_data_types(
      "MDPARAM.PARAMCD",
      local_available_data(c("MDPARAM", "MDPARAM"), c("raw", "sdtm"))
    ),
    c(MDPARAM = "raw")
  )
})

test_that("source names that are not syntactic R names are wrapped in backticks", {
  available <- local_available_data(domain = "MDPARAM", datasource = "my-md")

  expect_equal(
    read_data_types("MDPARAM.PARAMCD", available),
    c(MDPARAM = "`my-md`")
  )
  expect_equal(quote_datasource_name("sdtm"), "sdtm")
  expect_equal(quote_datasource_name("if"), "`if`")
})

test_that("executable programs read a metadata table from the source it is in", {
  # SETUP -------------------------------------------------------------------

  adam_specifications <- setup_study_dir(list(
    admd = c(
      "id: ADMD",
      "label: Parameter Analysis Dataset",
      "class: BASIC DATA STRUCTURE",
      "structure: One record per parameter",
      "keys: [STUDYID, TOPICCD]",
      "population:",
      "  base:",
      "    - domain: MDPARAM",
      "      depends: NA",
      "      filter: NA",
      "  global:",
      "    - filter: NA",
      "      depends: [NA]",
      "columns:",
      "  - id: STUDYID",
      "  - id: TOPICCD",
      "  - id: PARAM"
    )
  ))

  path_connector_config <- withr::local_tempdir()
  setup_testdata(
    testdata = "pharmaverse",
    test_data_path = path_connector_config,
    sdtm_domains = "dm"
  )
  # The metadata table sits in the source called `sdtm`, not `metadata`
  arrow::write_parquet(
    data.frame(
      STUDYID = "S1",
      TOPICCD = c("A", "B"),
      PARAM = c("Param A", "Param B")
    ),
    file.path(path_connector_config, "data", "sdtm", "mdparam.parquet")
  )
  cnt <- connector::connect(get_connector_config_path(path_connector_config))

  # ACT ---------------------------------------------------------------------

  actual <- generate_adam_code(
    adam_specifications = adam_specifications,
    path_connector_config = get_connector_config_path(path_connector_config),
    data_context = cnt
  )

  # EXPECT ------------------------------------------------------------------

  # Without a data context, the source is named by the table type
  expect_match(
    actual$programs[[1]],
    "cnt$metadata$read_cnt(tolower('MDPARAM'))",
    fixed = TRUE
  )

  # With a data context, the table is read from the source it was found in,
  # and every step can execute
  expect_match(
    actual$executable_programs[[1]],
    "cnt$sdtm$read_cnt(tolower('MDPARAM'))",
    fixed = TRUE
  )
  expect_true(all(actual$executable_program_sequence$can_execute))

  program <- remove_connector_write_step(actual$executable_programs[[1]])
  write_adam_programs(
    dir = path_connector_config,
    programs = list(program) |>
      stats::setNames(names(actual$executable_programs)[[1]])
  )
  program_file <- list.files(
    path_connector_config,
    pattern = "\\.R$",
    full.names = TRUE
  )
  run_env <- new.env()
  expect_no_error(source(program_file, local = run_env))
  expect_equal(run_env$ADMD$PARAM, c("Param A", "Param B"))
})

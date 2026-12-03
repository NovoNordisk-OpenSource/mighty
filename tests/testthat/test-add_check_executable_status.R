local_fake_data_context <- function(tables_by_source) {
  list(
    get_datasource_names = function() names(tables_by_source),
    get_tables = function(datasource) {
      purrr::imap(tables_by_source[[datasource]], \(cols, name) {
        list(name = name, variables = stats::setNames(as.list(cols), cols))
      }) |>
        unname()
    }
  )
}

test_that("determine_available_columns only counts tables in the source named by their type", {
  dc <- local_fake_data_context(list(
    sdtm = list(DM = c("USUBJID", "AGE"), MDVISIT = "AVISITN"),
    adam = list(ADSL = "USUBJID"),
    metadata = list(MDPARAM = "PARAMCD"),
    md = list(MDFLOW = "TOPICCD"),
    other = list(CUSTOM = "X", `my-data` = "Y")
  ))

  actual <- determine_available_columns(dc)

  # The generated code reads from cnt$sdtm, cnt$adam and cnt$metadata, so
  # MDVISIT (in sdtm), MDFLOW (in md) and the tables in `other` are skipped
  expect_equal(actual$domain, c("DM", "DM", "ADSL", "MDPARAM"))
  expect_equal(actual$domain_type, c("sdtm", "sdtm", "adam", "metadata"))
})

test_that("a table in a source not named by its type is reported as missing", {
  dc <- local_fake_data_context(list(
    sdtm = list(LB = "LBTESTCD"),
    raw = list(SV = "VISITNUM")
  ))
  available_cols <- determine_available_columns(dc)
  depend_cols <- data.table::data.table(
    column_name = c("LBTESTCD", "VISITNUM"),
    domain = c("LB", "SV"),
    domain_type = classify_data_domains(c("LB", "SV"))
  )

  actual <- find_missing_dependencies(depend_cols, available_cols)[[1]]

  expect_equal(actual$domain, "SV")
  expect_equal(actual$column_name, "VISITNUM")
})

test_that("Metadata columns in the data context satisfy MD* dependencies", {
  dc <- local_fake_data_context(list(
    sdtm = list(LB = c("USUBJID", "LBTESTCD")),
    metadata = list(MDPARAM = c("PARAMCD", "LBTESTCD"))
  ))
  available_cols <- determine_available_columns(dc)
  depend_cols <- data.table::data.table(
    column_name = c("LBTESTCD", "PARAMCD"),
    domain = c("LB", "MDPARAM"),
    domain_type = classify_data_domains(c("LB", "MDPARAM"))
  )

  expect_identical(find_missing_dependencies(depend_cols, available_cols), NA)

  # A metadata column that is truly absent is still reported as missing
  depend_cols_missing <- data.table::data.table(
    column_name = "PARAM",
    domain = "MDPARAM",
    domain_type = "metadata"
  )
  actual <- find_missing_dependencies(depend_cols_missing, available_cols)[[1]]
  expect_equal(actual$column_name, "PARAM")
  expect_equal(actual$domain_type, "metadata")
})

test_that("determine_available_columns reports what is available and what was skipped", {
  withr::local_options(mighty.verbosity_level = "debug")
  dc <- local_fake_data_context(list(
    sdtm = list(DM = c("USUBJID", "AGE"), MDVISIT = "AVISITN"),
    metadata = list(MDPARAM = "PARAMCD"),
    other = list(CUSTOM = "X", `my-data` = "Y")
  ))

  expect_snapshot(available <- determine_available_columns(dc))
  expect_equal(nrow(available), 3)
})

test_that("determine_available_columns is silent by default when nothing is skipped", {
  withr::local_options(mighty.verbosity_level = "verbose")
  dc <- local_fake_data_context(list(sdtm = list(DM = "USUBJID")))

  expect_silent(determine_available_columns(dc))
})

test_that("determine_available_columns is silent at quiet verbosity", {
  dc <- local_fake_data_context(list(
    sdtm = list(DM = "USUBJID"),
    other = list(CUSTOM = "X")
  ))

  expect_silent(determine_available_columns(dc))
})

test_that("warn_case_mismatches warns when a required column differs only in case", {
  # setup.R sets warn = 2, which turns the warning into an error inside a
  # snapshot test
  withr::local_options(warn = 1)
  available_cols <- data.frame(
    column_name = c("usubjid", "sex", "AGE"),
    domain = "DM",
    domain_type = "sdtm"
  )
  depend_cols <- list(
    data.table::data.table(
      column_name = c("USUBJID", "SEX"),
      domain = "DM",
      domain_type = "sdtm"
    ),
    NA,
    data.table::data.table(
      column_name = "SEX",
      domain = "DM",
      domain_type = "sdtm"
    )
  )

  expect_snapshot(warn_case_mismatches(depend_cols, available_cols))
})

test_that("warn_case_mismatches is silent for exact matches and truly missing columns", {
  available_cols <- data.frame(
    column_name = c("USUBJID", "AGE"),
    domain = "DM",
    domain_type = "sdtm"
  )
  depend_cols <- list(data.table::data.table(
    column_name = c("USUBJID", "SEX"),
    domain = "DM",
    domain_type = "sdtm"
  ))

  expect_silent(warn_case_mismatches(depend_cols, available_cols))
  expect_silent(warn_case_mismatches(list(NA), available_cols))
})

test_that("generate_adam_code warns when a column list has names in a different case", {
  trial_path <- withr::local_tempdir()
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

"
  mighty_yml_content <- readLines(test_path("fixtures", "_mighty_sdtm.yml")) |>
    paste(collapse = "\n")
  ui_data <- setup_study_dir(list("adsl" = yml, "_mighty" = mighty_yml_content))
  setup_testdata(
    testdata = "pharmaverse",
    test_data_path = trial_path,
    sdtm_domains = c("dm")
  )
  cols <- data.frame(
    datasource = "sdtm",
    table_name = "dm",
    column_name = c("studyid", "usubjid", "sex")
  )

  expect_warning(
    generate_adam_code(
      adam_specifications = ui_data,
      path_connector_config = get_connector_config_path(trial_path),
      data_context = cols
    ),
    "different upper/lower case"
  )
})

test_that("generate_adam_code does not warn about columns the specifications derive", {
  # An older ADSL with lower-case names in the adam source must not trigger the
  # case warning: ADSL columns come from the specifications, not from the data
  trial_path <- withr::local_tempdir()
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

"
  mighty_yml_content <- readLines(test_path("fixtures", "_mighty_sdtm.yml")) |>
    paste(collapse = "\n")
  ui_data <- setup_study_dir(list("adsl" = yml, "_mighty" = mighty_yml_content))
  setup_testdata(
    testdata = "pharmaverse",
    test_data_path = trial_path,
    sdtm_domains = c("dm")
  )
  cols <- data.frame(
    datasource = c(rep("sdtm", 3), rep("adam", 3)),
    table_name = c(rep("dm", 3), rep("adsl", 3)),
    column_name = c("STUDYID", "USUBJID", "SEX", "studyid", "usubjid", "sex")
  )

  expect_no_warning(
    generate_adam_code(
      adam_specifications = ui_data,
      path_connector_config = get_connector_config_path(trial_path),
      data_context = cols
    )
  )
})

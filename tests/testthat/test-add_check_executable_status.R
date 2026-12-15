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

test_that("generate_adam_code warns when the data has names in a different case", {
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
  # A source that returns lower-case names
  dm_path <- file.path(trial_path, "data", "sdtm", "dm.parquet")
  dm <- arrow::read_parquet(dm_path, mmap = FALSE)
  names(dm) <- tolower(names(dm))
  arrow::write_parquet(dm, dm_path)
  cnt <- connector::connect(get_connector_config_path(trial_path))

  expect_warning(
    generate_adam_code(
      adam_specifications = ui_data,
      path_connector_config = get_connector_config_path(trial_path),
      data_context = cnt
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
  arrow::write_parquet(
    data.frame(studyid = "S1", usubjid = "S1-01", sex = "F"),
    file.path(trial_path, "data", "adam", "adsl.parquet")
  )
  cnt <- connector::connect(get_connector_config_path(trial_path))

  expect_no_warning(
    generate_adam_code(
      adam_specifications = ui_data,
      path_connector_config = get_connector_config_path(trial_path),
      data_context = cnt
    )
  )
})

test_that("needed_domains collects action, dependency and read domains", {
  actions <- data.table::data.table(
    code_id = c("mighty_read_data", "mighty_col_mutate", "mighty_col_mutate"),
    domain = c("ADSL", "ADSL", "adae"),
    depend_cols = list(
      NA,
      data.table::data.table(
        column_name = c("SEX", "TRTSDT"),
        domain = c("dm", "ADSL"),
        domain_type = c("sdtm", "adam")
      ),
      data.table::data.table(
        column_name = c("X", "Y"),
        domain = c(NA, ""),
        domain_type = NA_character_
      )
    ),
    outputs = list(c("SV.VISITNUM", "MDVISIT.AVISIT"), "AGE", NA)
  )

  expect_equal(
    needed_domains(actions),
    c("ADSL", "ADAE", "DM", "SV", "MDVISIT")
  )
})

test_that("needed_domains handles actions without dependencies", {
  actions <- data.table::data.table(
    code_id = "mighty_col_mutate",
    domain = "ADSL",
    depend_cols = list(NA),
    outputs = list(NA)
  )

  expect_equal(needed_domains(actions), "ADSL")
})

test_that("generate_adam_code reads only the needed tables, with the same programs", {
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
  - id: AGE

"
  mighty_yml_content <- readLines(test_path("fixtures", "_mighty_sdtm.yml")) |>
    paste(collapse = "\n")
  ui_data <- setup_study_dir(list("adsl" = yml, "_mighty" = mighty_yml_content))
  # ADSL is also in the adam source: its data columns are used when ADSL is
  # written, so it must be read
  setup_testdata(
    testdata = "pharmaverse",
    test_data_path = trial_path,
    sdtm_domains = c("dm", "ae", "sv"),
    adam_domains = c("adsl"),
    remove_cols = data.table::data.table(domain = "dm", columns = "SEX")
  )
  cnt <- connector::connect(get_connector_config_path(trial_path))
  reads <- character(0)
  read_header <- dc_read_header
  local_mocked_bindings(dc_read_header = function(source, name) {
    reads <<- c(reads, name)
    read_header(source, name)
  })
  generate <- function() {
    generate_adam_code(
      adam_specifications = ui_data,
      path_connector_config = get_connector_config_path(trial_path),
      data_context = cnt
    )
  }

  needed <- generate()
  needed_reads <- reads
  reads <- character(0)
  local_mocked_bindings(needed_domains = function(actions) NULL)
  full <- generate()

  expect_setequal(dc_table_name(needed_reads), c("ADSL", "DM"))
  expect_true(all(c("AE", "SV") %in% dc_table_name(reads)))
  expect_identical(needed$executable_programs, full$executable_programs)
  expect_true(grepl("Filter cannot be applied", needed$executable_programs))
})

test_that("the case check compares with the data columns, not columns added by actions", {
  data_cols <- data.frame(
    column_name = "USUBJID",
    domain = "DM",
    domain_type = "sdtm"
  )
  checked_against <- NULL
  local_mocked_bindings(
    determine_available_columns = function(data_context) data_cols,
    process_action = function(action, ...) {
      action$can_execute <- TRUE
      action$removed_outputs <- list(NA)
      action$removed_depend_cols <- list(NA)
      action
    },
    # An action that adds a lower-case column after the read step
    update_available_columns_for_action = function(action, available_cols) {
      rbind(
        available_cols,
        data.frame(column_name = "sex", domain = "DM", domain_type = "sdtm")
      )
    },
    warn_case_mismatches = function(needed_cols, available_cols) {
      checked_against <<- available_cols
    }
  )
  actions <- data.table::data.table(
    code_id = c("mighty_read_data", "mighty_col_mutate"),
    domain = "DM",
    depend_cols = list(NA, NA),
    outputs = list("DM.SEX", "sex")
  )

  add_check_executable_status(actions, ui_data = NULL, data_context = list())

  expect_equal(checked_against, data_cols)
})

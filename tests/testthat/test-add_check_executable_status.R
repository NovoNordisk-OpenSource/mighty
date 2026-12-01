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

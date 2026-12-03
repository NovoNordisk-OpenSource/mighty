# determine_available_columns reports what is available and what was skipped

    Code
      available <- determine_available_columns(dc)
    Message
      > Data context: 3 sources, 2 tables, 3 columns available.
      i Skipped 1 table whose name is not a valid domain name: "other.my-data".
      i Skipped 2 tables not in the source named by their type (sdtm, adam, metadata): "sdtm.MDVISIT" and "other.CUSTOM".

# warn_case_mismatches warns when a required column differs only in case

    Code
      warn_case_mismatches(depend_cols, available_cols)
    Condition
      Warning:
      2 columns the programs read are available only with different upper/lower case, so they are treated as missing.
      x DM.USUBJID (data has DM.usubjid) and DM.SEX (data has DM.sex).
      i Names are matched case-sensitively. Check the case of the names your data source returns.


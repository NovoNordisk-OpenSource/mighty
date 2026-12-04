# the canary warns about a mismatch and reads the source table by table

    Code
      result <- dc_source_columns(cnt$sdtm, "sdtm", "DM")
    Condition
      Warning:
      Column names from `information_schema` for "sdtm.dm" differ from a direct read.
      x Only in the read: "USUBJID".
      i Reading the tables of "sdtm" one by one instead.

# a failing canary read warns and keeps the catalog result

    Code
      result <- dc_source_columns(testdata$cnt$sdtm, "sdtm", c("DM", "SV"))
    Condition
      Warning:
      Canary read of "sdtm.dm" failed, so its column names were not compared.
      x [INSUFFICIENT_PERMISSIONS] no SELECT on dm
      i Keeping the columns from `information_schema`.


# the canary warns about a mismatch and reads the source table by table

    Code
      result <- dc_source_columns(cnt$sdtm, "sdtm", "DM")
    Condition
      Warning:
      Column names from `information_schema` for "sdtm.dm" differ from a direct read.
      x Only in the read: "USUBJID".
      i Reading the tables of "sdtm" one by one instead.


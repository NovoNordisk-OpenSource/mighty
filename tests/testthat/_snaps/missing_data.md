# Invalid data_context fails before component repos are fetched

    Code
      generate_adam_code(adam_specifications = ui_data, data_context = list())
    Condition
      Error in `generate_adam_code()`:
      ! `data_context` must be a <connectors> object, a data frame of columns, or `NULL`.
      x You supplied an empty list.
      i Create one with `connector::connect("_connector.yml")`.
      i Or pass a data frame with columns datasource, table_name and column_name.

# An invalid column list fails before component repos are fetched

    Code
      generate_adam_code(adam_specifications = ui_data, data_context = cols)
    Condition
      Error in `generate_adam_code()`:
      ! A column list in `data_context` must have columns datasource, table_name, and column_name.
      x Missing: datasource.
      i You supplied columns table_name and column_name.
      i Add the source of each table, e.g. `cols$datasource <- "sdtm"`.
      i Valid sources: "sdtm", "adam", and "metadata".


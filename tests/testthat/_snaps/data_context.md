# as_data_context() rejects input that is not a connectors object

    Code
      as_data_context(list())
    Condition
      Error:
      ! `data_context` must be a <connectors> object, a data frame of columns, or `NULL`.
      x You supplied an empty list.
      i Create one with `connector::connect("_connector.yml")`.
      i Or pass a data frame with columns datasource, table_name and column_name.

---

    Code
      as_data_context("_connector.yml")
    Condition
      Error:
      ! `data_context` must be a <connectors> object, a data frame of columns, or `NULL`.
      x You supplied a string.
      i Create one with `connector::connect("_connector.yml")`.
      i Or pass a data frame with columns datasource, table_name and column_name.

# as_data_context() asks to wrap a single connector in connectors()

    Code
      as_data_context(single)
    Condition
      Error:
      ! `data_context` must be a named set of connectors, not a single connector.
      x You supplied a <ConnectorFS> object.
      i Wrap it with a datasource name, e.g. `connector::connectors(sdtm = <your connector>)`.

# as_data_context() asks to pick one config from nested_connectors

    Code
      as_data_context(cnt)
    Condition
      Error:
      ! `data_context` must be a single <connectors> object.
      x You supplied a nested connectors object with configs "study_a" and "study_b".
      i Pick one config, e.g. `data_context = cnt[["study_a"]]`.

# a column list ignores rows with an unknown datasource, with a warning

    Code
      dc <- as_data_context(cols)
    Condition
      Warning:
      Rows in `data_context` with datasource "raw" are ignored.
      i Valid sources: "sdtm", "adam", and "metadata".
      i mighty reads tables from the connectors with these names.

# invalid column lists give actionable errors

    Code
      as_data_context(column_list()[-1])
    Condition
      Error:
      ! A column list in `data_context` must have columns datasource, table_name, and column_name.
      x Missing: datasource.
      i You supplied columns table_name and column_name.
      i Add the source of each table, e.g. `cols$datasource <- "sdtm"`.
      i Valid sources: "sdtm", "adam", and "metadata".

---

    Code
      as_data_context(column_list()[-3])
    Condition
      Error:
      ! A column list in `data_context` must have columns datasource, table_name, and column_name.
      x Missing: column_name.
      i You supplied columns datasource and table_name.
      i Rename your columns, or select table_name and column_name from `information_schema.columns`.

---

    Code
      as_data_context(not_character)
    Condition
      Error:
      ! Column column_name in `data_context` must be character.
      x It is an integer vector.
      i Convert it with `as.character()`.

---

    Code
      as_data_context(with_empty)
    Condition
      Error:
      ! Column table_name in `data_context` must not have missing or empty values.
      x Missing or empty in row 2.
      i Remove these rows or fill in the names.

---

    Code
      as_data_context(unknown_only)
    Condition
      Error:
      ! No row in `data_context` has a valid datasource.
      x You supplied "my_catalog".
      i Valid sources: "sdtm", "adam", and "metadata".

# data_context$new() rejects a connector and a column list together

    Code
      data_context$new(connector = cnt, columns = column_list())
    Condition
      Error in `initialize()`:
      ! Supply either `connector` or `columns`, not both.


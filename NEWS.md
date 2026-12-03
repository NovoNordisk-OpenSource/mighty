# mighty (development version)

* `generate_adam_code()` now accepts a connector object from `connector::connect()`
  as `data_context`. Other input fails early with a clear error (#48).
* Steps that depend on a metadata (`MD*`) table are no longer always commented
  out in `executable_programs` when a `data_context` is given. A table only
  counts as available when it is in the connector source named by its type
  (`sdtm`, `adam` or `metadata`), because that is where the generated programs
  read it from.
* `generate_adam_code()` also accepts a data frame of `datasource`,
  `table_name` and `column_name` as `data_context`, for example from a
  database's `information_schema`. This avoids one query per table, which can
  take minutes on large databases. mighty now also says which tables it skips
  and why, and warns when a column differs from the specifications only in
  case (#130).

# mighty 0.1.0

* Initial CRAN submission.

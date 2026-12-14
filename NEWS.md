# mighty (development version)

* `generate_adam_code()` now accepts a connector object from `connector::connect()`
  as `data_context`. Other input fails early with a clear error (#48).
* Steps that depend on a metadata (`MD*`) table are no longer always commented
  out in `executable_programs` when a `data_context` is given. A table only
  counts as available when it is in the connector source named by its type
  (`sdtm`, `adam` or `metadata`), because that is where the generated programs
  read it from.
* `generate_adam_code()` builds the `data_context` much faster, with nothing
  to change on your side (#130):
  - Only the tables the specifications use are looked at; other tables in the
    connectors are no longer queried or read.
  - For databases (DuckDB, Postgres, MySQL/MariaDB and Databricks), the
    columns come from one `information_schema` query per source instead of
    one query per table. If that query fails, or a table is missing from its
    result, mighty reads those tables one by one as before. File sources are
    read table by table. On Databricks, table names are matched ignoring
    case, so `ADSL` finds the table `adsl`. A temporary table (DuckDB,
    Postgres) is read directly, since it hides a table of the same name.
  - The `information_schema` query only needs permission to see a table's
    metadata, not to read it. A table you can see but not read now counts as
    available, so its programs are generated and fail with the database's
    permission error when they run, instead of `generate_adam_code()` failing.
  - mighty now says which tables it skips and why (only for the tables the
    specifications use), and warns when a column differs from the
    specifications only in case. With
    `options(mighty.verbosity_level = "debug")` it also shows, per source, how
    the columns were read, how many tables and how long it took.

# mighty 0.1.0

* Initial CRAN submission.

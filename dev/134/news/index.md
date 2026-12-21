# Changelog

## mighty (development version)

- [`generate_adam_code()`](https://novonordisk-opensource.github.io/mighty/reference/generate_adam_code.md)
  now accepts a connector object from
  [`connector::connect()`](https://novonordisk-opensource.github.io/connector/reference/connect.html)
  as `data_context`. Other input fails early with a clear error
  ([\#48](https://github.com/NovoNordisk-OpenSource/mighty/issues/48)).
- Steps that depend on a metadata (`MD*`) table are no longer always
  commented out in `executable_programs` when a `data_context` is given.
  A table only counts as available when it is in the connector source
  named by its type (`sdtm`, `adam` or `metadata`), because that is
  where the generated programs read it from
  ([\#127](https://github.com/NovoNordisk-OpenSource/mighty/issues/127)).
- [`generate_adam_code()`](https://novonordisk-opensource.github.io/mighty/reference/generate_adam_code.md)
  builds the `data_context` much faster, with nothing to change on your
  side
  ([\#130](https://github.com/NovoNordisk-OpenSource/mighty/issues/130)):
  - Only the tables the specifications use are looked at; other tables
    in the connectors are no longer queried or read.
  - For databases (DuckDB, Postgres, MySQL/MariaDB and Databricks), the
    columns come from one `information_schema` query per source instead
    of one query per table. If that query fails, or a table is missing
    from its result, mighty reads those tables one by one as before.
    File sources are read table by table. On Databricks, schema and
    table names are matched in lower case without `LOWER()` in the
    query. Temporary tables now give the same columns as a direct read.
  - The `information_schema` query only needs permission to see a
    table’s metadata, not to read it. A table you can see but not read
    now counts as available, so its programs are generated and fail with
    the database’s permission error when they run, instead of
    [`generate_adam_code()`](https://novonordisk-opensource.github.io/mighty/reference/generate_adam_code.md)
    failing.
  - mighty now says which tables it skips and why (only for the tables
    the specifications use), and warns when a column differs from the
    specifications only in case. With
    `options(mighty.verbosity_level = "debug")` it also shows, per
    source, how the columns were read, how many tables and how long it
    took.

## mighty 0.1.0

- Initial GitHub release.

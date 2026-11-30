# mighty (development version)

* `generate_adam_code()` now accepts a connector object from `connector::connect()`
  as `data_context`. Other input fails early with a clear error (#48).
* Steps that depend on a metadata (`MD*`) table are no longer always commented
  out in `executable_programs` when a `data_context` is given. Available tables
  are now matched by their name, whatever the connector source is called.
* With a `data_context`, `executable_programs` now read each table from the
  connector source it was found in, so a table does not have to be in the
  source named by its type (e.g. an `MD*` table in the `sdtm` source).

# mighty 0.1.0

* Initial CRAN submission.

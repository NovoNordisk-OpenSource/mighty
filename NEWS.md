# mighty (development version)

* `generate_adam_code()` now accepts a connector object from `connector::connect()`
  as `data_context`. Other input fails early with a clear error (#48).
* Steps that depend on a metadata (`MD*`) table are no longer always commented
  out in `executable_programs` when a `data_context` is given. A table only
  counts as available when it is in the connector source named by its type
  (`sdtm`, `adam` or `metadata`), because that is where the generated programs
  read it from (#127).
* Test component repositories now pin `mighty.standards` to v0.1.0 (#136).

# mighty 0.1.0

* Initial GitHub release.

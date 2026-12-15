#' Data Context Class for Managing Table Metadata
#'
#' @description
#' An R6 class that manages metadata for multiple data tables across different
#' datasources. This class provides a centralized way to access table schemas,
#' variable information, and metadata without loading the actual data.
#'
#' @details
#' The `data_context` class is designed to work with `connector` objects that
#' provide access to different datasources (e.g., SDTM, ADaM). It automatically
#' discovers available tables and their variable structures, storing them as
#' `table_metadata` objects for efficient querying.
#'
#' Key features include:
#' \itemize{
#'   \item Automatic table discovery from connector datasources
#'   \item Variable type and label inspection without data loading
#'   \item Cross-datasource table and variable querying
#'   \item Read-only access to table metadata for safe exploration
#' }
#'
#' The class supports both immediate initialization with a connector or
#' deferred initialization for flexible setup workflows.
#' @importFrom R6 R6Class
#' @section Initialization Patterns:
#'
#' **Direct initialization:**
#' ```r
#' dc <- data_context$new(connector = my_connector)
#' ```
#'
#' **Deferred initialization:**
#' ```r
#' dc <- data_context$new()
#' dc$init_tables("sdtm")
#' ```
#'
#' @section Common Workflows:
#'
#' **Explore available data:**
#' ```r
#' # Discover datasources and tables
#' datasources <- dc$get_datasource_names()
#' tables <- dc$get_table_names(c("sdtm", "adam"))
#'
#' # Inspect table structure
#' dm_vars <- dc$get_table_variables("DM", "sdtm")
#' ```
#'
#' **Variable validation:**
#' ```r
#' # Check variable existence and properties
#' has_age <- dc$has_variables("DM", "AGE", "sdtm")
#' age_type <- dc$get_variable_type("DM", "AGE", "sdtm")
#' age_label <- dc$get_variable_label("DM", "AGE", "sdtm")
#' ```
#'
#' @examples
#' \dontrun{
#' # Initialize with connector
#' dc <- data_context$new(connector = my_connector)
#'
#' # Explore available data
#' datasources <- dc$get_datasource_names()
#' sdtm_tables <- dc$get_table_names("sdtm")
#'
#' # Variable inspection
#' has_age <- dc$has_variables("DM", "AGE", "sdtm")
#' age_type <- dc$get_variable_type("DM", "AGE", "sdtm")
#' age_label <- dc$get_variable_label("DM", "AGE", "sdtm")
#'
#' # Get overview
#' dc$print()
#'
#' # Access metadata (read-only)
#' all_tables <- dc$tables
#' }
#'
#' @noRd
data_context <- R6::R6Class(
  classname = "data_context",
  public = list(
    #' @description
    #' Create a new data_context instance
    #'
    #' @param connector Optional connector object. If provided, tables will be
    #'   automatically initialized from all available datasources.
    #' @param tables Optional character vector of domain names (upper case,
    #'   e.g. `"DM"`). Only these tables are read from the connector. `NULL`
    #'   (default) reads every table.
    #'
    #' @return A new `data_context` object
    #'
    #' @examples
    #' \dontrun{
    #' # Create with connector
    #' dc <- data_context$new(connector = my_connector)
    #'
    #' # Create empty
    #' dc <- data_context$new()
    #' }
    initialize = function(connector = NULL, tables = NULL) {
      dc_initialize(connector, private, tables)
    },

    #' @description
    #' Get names of available datasources
    #'
    #' @return Character vector of datasource names, or empty vector if no connector
    #'
    #' @examples
    #' \dontrun{
    #' datasources <- dc$get_datasource_names()
    #' print(datasources)  # e.g., c("sdtm", "adam")
    #' }
    get_datasource_names = function() {
      dc_get_datasource_names(private)
    },

    #' @description
    #' Get available table names from specified datasources
    #'
    #' @param datasources Character vector of datasource names to include.
    #'   Default is "sdtm".
    #' @param prefix_datasource Logical indicating whether to prefix table names
    #'   with datasource name. Default is FALSE.
    #'
    #' @return Named list where names are "datasource.tablename" and values are
    #'   table names (optionally prefixed with datasource)
    #'
    #' @examples
    #' \dontrun{
    #' # Get SDTM table names
    #' sdtm_tables <- dc$get_table_names("sdtm")
    #'
    #' # Get table names with datasource prefix
    #' prefixed_tables <- dc$get_table_names("sdtm", prefix_datasource = TRUE)
    #'
    #' # Get tables from multiple datasources
    #' all_tables <- dc$get_table_names(c("sdtm", "adam", "metadata"))
    #' }
    get_table_names = function(
      datasources = c("sdtm"),
      prefix_datasource = FALSE
    ) {
      dc_get_table_names(datasources, prefix_datasource, private)
    },

    #' @description
    #' Get table metadata objects from specified datasources
    #'
    #' @param datasources Character vector of datasource names to include.
    #'   Default is "sdtm".
    #'
    #' @return Named list of `table_metadata` objects, keyed by "datasource.tablename"
    #'
    #' @examples
    #' \dontrun{
    #' # Get SDTM table metadata
    #' sdtm_tables <- dc$get_tables("sdtm")
    #'
    #' # Access specific table
    #' dm_table <- sdtm_tables[["sdtm.DM"]]
    #'
    #' # Get tables from multiple datasources
    #' all_tables <- dc$get_tables(c("sdtm", "adam"))
    #' }
    get_tables = function(datasources = c("sdtm")) {
      dc_get_tables(datasources, private)
    },

    #' @description
    #' Get variable schema for a specific table
    #'
    #' @param table_name Character string specifying the table name
    #' @param datasource Character string specifying the datasource name.
    #'   Default is "sdtm".
    #'
    #' @return tibble or data.frame containing variable schema (0 rows with column types)
    #'
    #' @examples
    #' \dontrun{
    #' # Get DM table variables
    #' dm_vars <- dc$get_table_variables("DM", "sdtm")
    #'
    #' # Inspect variable types
    #' sapply(dm_vars, class)
    #' }
    get_table_variables = function(table_name, datasource = "sdtm") {
      dc_get_table_variables(table_name, datasource, private)
    },

    #' @description
    #' Check if a variable exists in a specific table
    #'
    #' @param table_name Character string specifying the table name
    #' @param variable_name Character vector specifying the variable names
    #' @param datasource Character string specifying the datasource name.
    #'   Default is "sdtm".
    #'
    #' @return Logical value indicating whether the variable exists
    #'
    #' @examples
    #' \dontrun{
    #' # Check if AGE exists in DM table
    #' has_age <- dc$has_variables("DM", "AGE", "sdtm")
    #'
    #' # Check multiple variables
    #' variables_exist <- dc$has_variables("DM", c("AGE", "SEX", "RACE"), "sdtm")
    #' }
    has_variables = function(table_name, variable_name, datasource = "sdtm") {
      dc_has_variables(table_name, variable_name, datasource, private)
    },

    #' @description
    #' Get the data type of a specific variable
    #'
    #' @param table_name Character string specifying the table name
    #' @param variable_name Character string specifying the variable name
    #' @param datasource Character string specifying the datasource name.
    #'   Default is "sdtm".
    #'
    #' @return Character vector of class names, or NULL if variable doesn't exist
    #'
    #' @examples
    #' \dontrun{
    #' # Get AGE variable type
    #' age_type <- dc$get_variable_type("DM", "AGE", "sdtm")
    #' print(age_type)  # e.g., "numeric"
    #'
    #' # Check types for multiple variables
    #' var_types <- sapply(c("AGE", "SEX", "USUBJID"),
    #'                    function(var) dc$get_variable_type("DM", var, "sdtm"))
    #' }
    get_variable_type = function(
      table_name,
      variable_name,
      datasource = "sdtm"
    ) {
      dc_get_variable_type(table_name, variable_name, datasource, private)
    },

    #' @description
    #' Get the label attribute of a specific variable
    #'
    #' @param table_name Character string specifying the table name
    #' @param variable_name Character string specifying the variable name
    #' @param datasource Character string specifying the datasource name.
    #'   Default is "sdtm".
    #'
    #' @return Character string containing the variable label, or NULL if
    #'   variable doesn't exist or has no label attribute
    #'
    #' @examples
    #' \dontrun{
    #' # Get AGE variable label
    #' age_label <- dc$get_variable_label("DM", "AGE", "sdtm")
    #' print(age_label)  # e.g., "Age"
    #'
    #' # Get labels for multiple variables
    #' var_labels <- sapply(c("AGE", "SEX", "RACE"),
    #'                     function(var) dc$get_variable_label("DM", var, "sdtm"))
    #' }
    get_variable_label = function(
      table_name,
      variable_name,
      datasource = "sdtm"
    ) {
      dc_get_variable_label(table_name, variable_name, datasource, private)
    },

    #' @description
    #' Print a summary of the data context
    #'
    #' @details
    #' Prints information about the number of tables and their variable counts.
    #' Useful for getting an overview of the available data structure.
    #'
    #' @examples
    #' \dontrun{
    #' # Print summary
    #' dc$print()
    #' }
    print = function() {
      dc_print(self, private)
    }
  ),
  active = list(
    #' @field tables List of `table_metadata` objects, keyed by "datasource.tablename"
    tables = \() private$.tables
  ),
  private = list(
    .tables = NULL,
    .cnt = NULL,
    .datasources = NULL
  )
)

#' @noRd
dc_initialize <- function(connector, private, tables = NULL) {
  private$.tables <- list()
  private$.cnt <- connector
  private$.datasources <- character(0)
  if (!is.null(connector)) {
    dc_init_tables(NULL, private, tables)
  }
}

#' @noRd
zero_row_data_frame <- function(column_names) {
  structure(
    rep(list(logical(0)), length(column_names)),
    names = column_names,
    class = "data.frame",
    row.names = integer(0)
  )
}

#' Normalize a table name to a domain name
#'
#' @description
#' Upper case, file extension removed (`dm.parquet` becomes `DM`). Used for
#' connector listings and for the `tables` argument.
#'
#' @noRd
dc_table_name <- function(x) {
  toupper(sub("\\.[^.]+$", "", x))
}

#' Build the tables from the connectors
#'
#' @description
#' One route per source, see `dc_source_columns()`. Tables read one by one
#' keep their column types and labels; tables from the catalog get zero-row
#' logical columns (types aren't used by the generation).
#'
#' @param datasourcename `NULL` for every source in the connectors, or one
#'   source name.
#' @param tables `NULL` to read every listed table, or the domain names to
#'   read (compared with `dc_table_name()` of the listed names).
#'
#' @noRd
dc_init_tables <- function(datasourcename, private, tables = NULL) {
  if (!is.null(datasourcename)) {
    private$.datasources <- c(datasourcename)
  } else {
    private$.datasources <- names(private$.cnt)
  }
  for (ds in private$.datasources) {
    zephyr::msg_debug(paste0("Adding tables from ", ds))
    source <- private$.cnt[[ds]]
    if (is.null(source)) {
      zephyr::msg_debug(paste0("No datasource '", ds, "'."))
      next
    }
    result <- dc_source_columns(source, ds, tables)
    n_tables <- length(result$listed)
    seconds <- format(round(result$seconds, 1), nsmall = 1)
    route <- result$route
    if (n_tables == 0 && result$n_listed == 0) {
      zephyr::msg_debug(paste0("No data in ", ds))
    } else if (n_tables == 0) {
      n_listed <- result$n_listed
      zephyr::msg_debug("{ds}: no needed tables ({n_listed} listed)")
    } else {
      zephyr::msg_debug("{ds}: {route}, {n_tables} table{?s}, {seconds} s")
    }
    for (name in result$listed) {
      domain_name <- dc_table_name(name)
      variables <- result$headers[[name]]
      if (is.null(variables)) {
        variables <- zero_row_data_frame(
          result$columns$column_name[result$columns$table_name == name]
        )
      }
      private$.tables[[paste0(ds, ".", domain_name)]] <- table_metadata$new(
        name = domain_name,
        datasource = ds,
        variables = variables
      )
      zephyr::msg_debug(paste0("Adding ", ds, ".", domain_name, " from ", name))
    }
  }
}

#' Find the columns of the needed tables of one source
#'
#' @description
#' Chooses the route automatically:
#' 1. List the source and keep the needed tables.
#' 2. Not a `ConnectorDBI` (e.g. files): read each needed table
#'    (`dc_read_header()`).
#' 3. `ConnectorDBI`: one `information_schema.columns` query for the needed
#'    tables (`dc_catalog_columns()`). If there is no known schema, or the
#'    query fails, read each table instead.
#' 4. Needed tables the catalog has no columns for are read one by one.
#'
#' With `options(mighty.data_context_canary = TRUE)`, one table per source
#' that used the catalog is also read directly and the column names are
#' compared. On a mismatch, it warns and reads every table of that source.
#' If the canary read itself fails (e.g. no read permission), it warns and
#' keeps the catalog result.
#'
#' Written so it can become a connector method later.
#'
#' @param source A connector, e.g. `cnt$sdtm`.
#' @param datasource Its name in the connectors object.
#' @param tables `NULL` for every listed table, or the domain names to read.
#'
#' @return A list:
#'   - `columns`: data frame with `datasource`, `table_name` (as listed) and
#'     `column_name`, one row per column, in column order;
#'   - `headers`: zero-row data frames of the tables read one by one, named
#'     by the listed name;
#'   - `listed`: the needed listed names, in listing order;
#'   - `n_listed`: the number of tables the source lists, needed or not;
#'   - `route`: a label for the debug message;
#'   - `seconds`: the time taken.
#'
#' @noRd
dc_source_columns <- function(source, datasource, tables = NULL) {
  start <- Sys.time()
  all_listed <- unique(as.character(source$list_content_cnt()))
  listed <- dc_needed_listing(all_listed, tables)
  result <- dc_route_columns(source, datasource, listed)
  result$listed <- listed
  result$n_listed <- length(all_listed)
  result$seconds <- as.numeric(difftime(Sys.time(), start, units = "secs"))
  result
}

#' @noRd
dc_route_columns <- function(source, datasource, listed) {
  per_table <- function(names, route) {
    headers <- stats::setNames(
      lapply(names, \(name) dc_read_header(source, name)),
      names
    )
    list(
      columns = dc_header_rows(datasource, headers),
      headers = headers,
      route = route
    )
  }
  if (length(listed) == 0) {
    return(per_table(character(0), "no needed tables"))
  }
  if (!inherits_connector_class(source, "ConnectorDBI")) {
    return(per_table(listed, "per-table (not a DBI source)"))
  }

  # Only the catalog route is guarded: errors of the per-table reads propagate
  catalog <- tryCatch(
    dc_catalog_columns(source, listed),
    error = function(e) e
  )
  if (inherits(catalog, "error")) {
    # Logged here rather than in the handler, so the handler has no side effects
    message <- conditionMessage(catalog)
    zephyr::msg_debug(
      "{datasource}: catalog query failed, reading tables one by one: {message}"
    )
    return(per_table(listed, "per-table (catalog query failed)"))
  }
  if (is.null(catalog)) {
    return(per_table(listed, "per-table (no default schema known)"))
  }

  found <- listed[listed %in% catalog$table_name]
  missing <- listed[!listed %in% found]
  if (
    isTRUE(getOption("mighty.data_context_canary", FALSE)) &&
      length(found) > 0 &&
      !dc_canary_matches(source, datasource, found[[1]], catalog)
  ) {
    return(per_table(listed, "per-table (canary mismatch)"))
  }

  read <- per_table(missing, NULL)
  catalog <- catalog[catalog$table_name %in% found, , drop = FALSE]
  columns <- rbind(
    data.frame(
      datasource = rep(datasource, nrow(catalog)),
      table_name = catalog$table_name,
      column_name = catalog$column_name
    ),
    read$columns
  )
  route <- if (length(missing) == 0) {
    "catalog query"
  } else {
    paste0(
      "catalog query + per-table for ",
      length(missing),
      if (length(missing) == 1) " table" else " tables"
    )
  }
  list(columns = columns, headers = read$headers, route = route)
}

#' @noRd
dc_header_rows <- function(datasource, headers) {
  column_name <- lapply(headers, names)
  n <- lengths(column_name)
  data.frame(
    datasource = rep(datasource, sum(n)),
    table_name = rep(names(headers), n),
    column_name = as.character(unlist(column_name, use.names = FALSE))
  )
}

#' Compare the catalog's column names with a direct read of one table
#'
#' @return `TRUE` if they match, or if the read fails (with a warning: the
#'   canary is a development check and must not stop the run). Otherwise warns
#'   and returns `FALSE`.
#'
#' @noRd
dc_canary_matches <- function(source, datasource, table, catalog) {
  key <- paste0(datasource, ".", table)
  header <- tryCatch(dc_read_header(source, table), error = function(e) e)
  if (inherits(header, "error")) {
    cli::cli_warn(
      c(
        "Canary read of {.val {key}} failed, so its column names were not compared.",
        "x" = conditionMessage(header),
        "i" = "Keeping the columns from {.code information_schema}."
      ),
      call = NULL
    )
    return(TRUE)
  }
  read_names <- names(header)
  catalog_names <- catalog$column_name[catalog$table_name == table]
  only_catalog <- setdiff(catalog_names, read_names)
  only_read <- setdiff(read_names, catalog_names)
  if (length(only_catalog) == 0 && length(only_read) == 0) {
    return(TRUE)
  }
  cli::cli_warn(
    c(
      "Column names from {.code information_schema} for {.val {key}} differ from a direct read.",
      "x" = if (length(only_catalog) > 0) {
        "Only in {.code information_schema}: {.val {only_catalog}}."
      },
      "x" = if (length(only_read) > 0) "Only in the read: {.val {only_read}}.",
      "i" = "Reading the tables of {.val {datasource}} one by one instead."
    ),
    call = NULL
  )
  FALSE
}

#' Query the column names of the listed tables from `information_schema`
#'
#' @description
#' One query, in chunks of 500 names. With `catalog` and `schema` fields the
#' schema and table names are lower-cased (`"ADSL"` finds `adsl` and is
#' returned as `"ADSL"`); otherwise they must match exactly. Names that are also a
#' DuckDB temporary table are left out, so they are read one by one.
#'
#' Known limit: the first-schema rule only sees what the catalog returns. If an
#' earlier schema in the search order has a same-named object the catalog does
#' not show (a Postgres materialized view, or a table without privileges), the
#' columns of the table in the later schema are returned, while an unqualified
#' read uses the earlier object. DuckDB resolves names ignoring case, but the
#' temporary-table check compares them exactly, so a temporary `DM` next to a
#' permanent `dm` is not detected and `dm` gets the permanent table's columns.
#'
#' @param source A `ConnectorDBI`.
#' @param listed Table names as listed by the source.
#'
#' @return `NULL` if no schema is known for the source, otherwise a data frame
#'   with `table_name` and `column_name`, one row per column, tables in the
#'   order of `listed` and columns in table order. Errors propagate (the caller
#'   falls back to reading each table).
#'
#' @noRd
dc_catalog_columns <- function(source, listed) {
  conn <- source$conn
  scope <- dc_catalog_scope(source)
  if (is.null(scope) || length(scope$schemas) == 0) {
    return(NULL)
  }
  # Quoted like the connectors quote their reads; never paste quotes in, since
  # Spark (ANSI mode off) reads "x" as a string
  reference <- DBI::dbQuoteIdentifier(
    conn,
    if (is.null(scope$catalog)) {
      DBI::Id(schema = "information_schema", table = "columns")
    } else {
      DBI::Id(
        catalog = scope$catalog,
        schema = "information_schema",
        table = "columns"
      )
    }
  )
  quote_list <- function(x) {
    paste(DBI::dbQuoteString(conn, x), collapse = ", ")
  }
  # With `ignore_case`, lower-case the names in R rather than LOWER() in SQL:
  # LOWER() on the catalog columns keeps the engine from filtering by name
  ignore_case <- isTRUE(scope$ignore_case)
  table_key <- function(x) if (ignore_case) tolower(x) else x
  where <- paste0(
    "table_schema IN (",
    quote_list(table_key(scope$schemas)),
    ")"
  )
  if (!is.null(scope$table_catalog)) {
    where <- paste0(
      where,
      " AND table_catalog = ",
      DBI::dbQuoteString(conn, scope$table_catalog)
    )
  }
  if (!is.null(scope$temp_catalog)) {
    # A temporary table shadows a table of the same name in the catalog: leave
    # those names to the per-table reads
    where <- paste0(
      where,
      " AND table_name NOT IN (SELECT table_name FROM information_schema.tables",
      " WHERE table_catalog = ",
      DBI::dbQuoteString(conn, scope$temp_catalog),
      ")"
    )
  }
  # With `ignore_case`, "ADSL" finds the table `adsl`, as a read of "ADSL"
  # does. Each table is queried once, then returned under every listed
  # spelling.
  keys <- unique(table_key(listed))
  chunks <- split(keys, ceiling(seq_along(keys) / 500))
  rows <- lapply(chunks, function(chunk) {
    x <- dc_query(
      conn,
      paste0(
        "SELECT table_schema, table_name, column_name, ordinal_position",
        " FROM ",
        reference,
        " WHERE ",
        where,
        " AND table_name IN (",
        quote_list(chunk),
        ")"
      )
    )
    # MySQL returns upper-case headers
    names(x) <- tolower(names(x))
    data.frame(
      table_schema = as.character(x$table_schema),
      table_name = as.character(x$table_name),
      column_name = trimws(as.character(x$column_name)),
      ordinal_position = as.numeric(x$ordinal_position)
    )
  })
  x <- do.call(rbind, unname(rows))
  # A table in several schemas: keep the first schema in search order, the one
  # an unqualified name resolves to
  rank <- if (ignore_case) {
    match(tolower(x$table_schema), tolower(scope$schemas))
  } else {
    match(x$table_schema, scope$schemas)
  }
  x <- x[!is.na(rank), , drop = FALSE]
  rank <- rank[!is.na(rank)]
  found <- table_key(x$table_name)
  if (nrow(x) > 0) {
    keep <- rank == stats::ave(rank, found, FUN = min)
    x <- x[keep, , drop = FALSE]
    found <- found[keep]
  }
  # Rows of each listed name, in column order, under the listed spelling
  in_order <- order(x$ordinal_position)
  rows <- unname(split(in_order, found[in_order])[table_key(listed)])
  data.frame(
    table_name = rep(listed, lengths(rows)),
    column_name = x$column_name[unlist(rows)]
  )
}

#' Where the tables of a DBI source live
#'
#' @description
#' From the connector's `catalog` and `schema` fields (connector.databricks),
#' otherwise from the connection (`dc_default_schema()`). With the fields, the
#' schema and table names are lower-cased and matched exactly: Unity Catalog
#' stores names in lower case, while users may write them in upper case. A name
#' a catalog stores in another case is missed and read on its own. A schema
#' from the connection is the stored name, so it is matched exactly.
#'
#' @return `NULL`, or a list with `catalog` (for the `information_schema`
#'   reference, or `NULL`), `table_catalog` (a `table_catalog` filter, or
#'   `NULL`), `schemas` (in resolution order), `ignore_case` and `temp_catalog`
#'   (the catalog of temporary tables that shadow the tables in `schemas`, or
#'   `NULL`).
#'
#' @noRd
dc_catalog_scope <- function(source) {
  catalog <- dc_string_field(source, "catalog")
  schema <- dc_string_field(source, "schema")
  if (!is.null(catalog) && !is.null(schema)) {
    return(list(
      catalog = catalog,
      table_catalog = NULL,
      schemas = schema,
      ignore_case = TRUE
    ))
  }
  dc_default_schema(source$conn)
}

#' @noRd
dc_string_field <- function(source, name) {
  x <- source[[name]]
  if (is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)) x else NULL
}

#' Default schema of a connection, by engine
#'
#' @description
#' Only engines verified locally: DuckDB, Postgres (RPostgres) and MySQL or
#' MariaDB (RMariaDB, RMySQL). Others, e.g. SQL Server or Snowflake through
#' odbc, return `NULL` and take the per-table route.
#'
#' @return See `dc_catalog_scope()`.
#'
#' @noRd
dc_default_schema <- function(conn) {
  if (inherits(conn, "duckdb_connection")) {
    # DuckDB can have several databases attached, and its information_schema
    # shows all of them. Temporary tables live in the catalog `temp`, which an
    # unqualified name resolves to first.
    x <- dc_query(
      conn,
      "SELECT current_database() AS db, current_schema() AS sch"
    )
    return(list(
      catalog = NULL,
      table_catalog = as.character(x$db),
      schemas = as.character(x$sch),
      temp_catalog = "temp"
    ))
  }
  if (inherits(conn, "PqConnection")) {
    # The search path in order, including pg_temp: an unqualified name resolves
    # to the first schema that has the table, and a temporary table shadows a
    # permanent one
    x <- dc_query(
      conn,
      paste(
        "SELECT s.name FROM unnest(current_schemas(true))",
        "WITH ORDINALITY AS s(name, position) ORDER BY s.position"
      )
    )
    return(list(
      catalog = NULL,
      table_catalog = NULL,
      schemas = as.character(x[[1]])
    ))
  }
  if (inherits(conn, c("MariaDBConnection", "MySQLConnection"))) {
    x <- dc_query(conn, "SELECT DATABASE() AS db")
    schema <- as.character(x[[1]])
    return(list(
      catalog = NULL,
      table_catalog = NULL,
      schemas = schema[!is.na(schema)]
    ))
  }
  NULL
}

#' Run a query (a wrapper so tests can count queries)
#' @noRd
dc_query <- function(conn, sql) {
  DBI::dbGetQuery(conn, sql)
}

#' Keep the needed tables of a source's listing
#'
#' @param listed The source's listing, deduplicated (some engines list a table
#'   once per schema, e.g. DuckDB).
#'
#' @noRd
dc_needed_listing <- function(listed, tables = NULL) {
  if (!is.null(tables)) {
    listed <- listed[dc_table_name(listed) %in% toupper(tables)]
  }
  listed
}

#' Read the columns of one table, without its rows
#'
#' @description
#' The per-table route. Errors propagate, so a table that can't be read stops
#' the generation as before, instead of silently counting as missing.
#'
#' @noRd
dc_read_header <- function(source, name) {
  source$tbl_cnt(name) |>
    utils::head(0) |>
    dplyr::collect()
}

#' @noRd
dc_get_datasource_names <- function(private) {
  if (is.null(private$.datasources)) {
    return(character(0))
  }
  private$.datasources
}

#' @noRd
dc_get_table_names <- function(
  datasources = c("sdtm"),
  prefix_datasource = FALSE,
  private
) {
  table_names <- list()
  for (table in private$.tables) {
    if (table$datasource %in% datasources) {
      table_names[paste0(table$datasource, ".", table$name)] <-
        paste0(
          ifelse(prefix_datasource, paste0(table$datasource, "."), ""),
          table$name
        )
    }
  }
  table_names
}

#' @noRd
dc_get_tables <- function(datasources = c("sdtm"), private) {
  tables <- list()
  for (table in private$.tables) {
    if (table$datasource %in% datasources) {
      tables[[paste0(table$datasource, ".", table$name)]] <- table
    }
  }
  tables
}

#' @noRd
dc_get_table_variables <- function(table_name, datasource = "sdtm", private) {
  return(
    dc_get_tables(c(datasource), private)[[paste0(
      datasource,
      ".",
      table_name
    )]]$variables
  )
}

#' @noRd
dc_has_variables <- function(
  table_name,
  variable_names,
  datasource = "sdtm",
  private
) {
  variables <- dc_get_table_variables(table_name, datasource, private)
  return(all(variable_names %in% names(variables)))
}

#' @noRd
dc_get_variable_type <- function(
  table_name,
  variable_name,
  datasource = "sdtm",
  private
) {
  if (dc_has_variables(table_name, variable_name, datasource, private)) {
    variable <- dc_get_table_variables(table_name, datasource, private)[
      variable_name
    ]
    return(class(variable[[1]]))
  }
  return(NULL)
}

#' @noRd
dc_get_variable_label <- function(
  table_name,
  variable_name,
  datasource = "sdtm",
  private
) {
  if (dc_has_variables(table_name, variable_name, datasource, private)) {
    variable <- dc_get_table_variables(table_name, datasource, private)[
      variable_name
    ]
    return(attr(variable[[1]], "label"))
  }
  return(NULL)
}

#' @noRd
dc_print <- function(self, private) {
  cat("data_context Summary:\n")
  cat("=====================\n")
  cat("Tables:", length(private$.tables), "\n")

  for (table_name in names(private$.tables)) {
    table_meta <- private$.tables[[table_name]]
    cat(sprintf(
      "Table: %s (%d variables)\n",
      table_name,
      ncol(table_meta$variables)
    ))
  }
}

#' Convert the `data_context` argument to a data_context object
#'
#' @description
#' Lets users pass the `connectors` object they already use, instead of
#' building the internal `data_context` class themselves.
#'
#' @param x `NULL`, a `connectors` object from `connector::connect()`, or a
#'   `data_context` object.
#' @param tables `NULL` to read every table, or the domain names the
#'   specifications use (`needed_domains()`); other tables are not read.
#' @param call The calling environment, used in the error message.
#'
#' @return `NULL` if `x` is `NULL`, otherwise a `data_context` object.
#'
#' @noRd
as_data_context <- function(x, tables = NULL, call = rlang::caller_env()) {
  check_data_context(x, call = call)
  if (is.null(x) || inherits(x, "data_context")) {
    return(x)
  }
  data_context$new(x, tables = tables)
}

#' Check the type of the `data_context` argument
#'
#' @description
#' Checks the type only and builds nothing. Building a `data_context` queries
#' every data source and can be slow, so callers check early and build late
#' (see `as_data_context()`).
#'
#' @inheritParams as_data_context
#'
#' @return `x`, invisibly. Errors if `x` is not a valid `data_context` input.
#'
#' @noRd
check_data_context <- function(x, call = rlang::caller_env()) {
  if (
    is.null(x) ||
      inherits(x, "data_context") ||
      inherits_connector_class(x, "connectors")
  ) {
    return(invisible(x))
  }
  # connector::connect() returns this when the YAML holds several configs.
  # It is a list of connectors objects, one per config name.
  if (inherits_connector_class(x, "nested_connectors")) {
    config_names <- names(x)
    example <- sprintf('data_context = cnt[["%s"]]', config_names[[1]])
    cli::cli_abort(
      c(
        "{.arg data_context} must be a single {.cls connectors} object.",
        "x" = "You supplied a nested connectors object with configs {.val {config_names}}.",
        "i" = "Pick one config, e.g. {.code {example}}."
      ),
      call = call
    )
  }
  # A single connection, e.g. from connector::connector_fs(). It has no
  # datasource name, so mighty can't tell whether it holds SDTM, ADaM or
  # metadata tables.
  if (inherits_connector_class(x, "Connector")) {
    cli::cli_abort(
      c(
        "{.arg data_context} must be a named set of connectors, not a single connector.",
        "x" = "You supplied a {.cls {class(x)[[1]]}} object.",
        "i" = "Wrap it with a datasource name, e.g. {.code connector::connectors(sdtm = <your connector>)}."
      ),
      call = call
    )
  }
  cli::cli_abort(
    c(
      "{.arg data_context} must be a {.cls connectors} object or {.code NULL}.",
      "x" = "You supplied {.obj_type_friendly {x}}.",
      "i" = "Create one with {.code connector::connect(\"_connector.yml\")}."
    ),
    call = call
  )
}

#' Check for a connector class across connector versions
#'
#' @description
#' connector 1.0.0 uses S3 classes (`"connectors"`). Later versions use S7
#' classes, whose names carry the package prefix (`"connector::connectors"`).
#'
#' @param x Object to check.
#' @param class Class name without the package prefix.
#'
#' @return `TRUE` or `FALSE`.
#'
#' @noRd
inherits_connector_class <- function(x, class) {
  inherits(x, c(class, paste0("connector::", class)))
}

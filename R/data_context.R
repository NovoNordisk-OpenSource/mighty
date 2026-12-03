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
    #' @param columns Optional data frame with columns `datasource`,
    #'   `table_name` and `column_name`, one row per column. Builds the tables
    #'   from this list instead of querying a connector. Variable types and
    #'   labels are unknown in this mode.
    #'
    #' @return A new `data_context` object
    #'
    #' @examples
    #' \dontrun{
    #' # Create with connector
    #' dc <- data_context$new(connector = my_connector)
    #'
    #' # Create from a column list
    #' dc <- data_context$new(columns = cols)
    #'
    #' # Create empty
    #' dc <- data_context$new()
    #' }
    initialize = function(connector = NULL, columns = NULL) {
      dc_initialize(connector, private, columns)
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
dc_initialize <- function(
  connector,
  private,
  columns = NULL,
  call = rlang::caller_env()
) {
  if (!is.null(connector) && !is.null(columns)) {
    cli::cli_abort(
      "Supply either {.arg connector} or {.arg columns}, not both.",
      call = call
    )
  }
  private$.tables <- list()
  private$.cnt <- connector
  private$.datasources <- character(0)
  if (!is.null(columns)) {
    dc_init_columns(columns, private, call = call)
  } else if (!is.null(connector)) {
    dc_init_tables(NULL, private)
  }
}

#' Build the tables from a column list
#'
#' @description
#' One `table_metadata` per `datasource.TABLE`, holding a zero-row data frame
#' with the listed column names. No data source is queried.
#'
#' @noRd
dc_init_columns <- function(columns, private, call = rlang::caller_env()) {
  columns <- normalise_column_list(columns, warn = TRUE, call = call)
  private$.datasources <- unique(columns$datasource)
  # paste(), not paste0(): with zero rows, paste0() recycles "." to one key
  keys <- paste(columns$datasource, columns$table_name, sep = ".")
  # split() keeps it linear in the number of rows; factor levels keep the
  # tables in the order they were listed
  first_row <- !duplicated(keys)
  column_names <- split(
    columns$column_name,
    factor(keys, levels = unique(keys))
  )
  for (i in which(first_row)) {
    key <- keys[[i]]
    private$.tables[[key]] <- table_metadata$new(
      name = columns$table_name[[i]],
      datasource = columns$datasource[[i]],
      variables = zero_row_data_frame(column_names[[key]])
    )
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

#' Normalise a table name to a domain name
#'
#' @description
#' Upper case, file extension removed (`dm.parquet` becomes `DM`). Used for
#' both connector listings and column lists, so both give the same names.
#'
#' @noRd
dc_table_name <- function(x) {
  toupper(sub("\\.[^.]+$", "", x))
}

#' @noRd
dc_init_tables <- function(datasourcename, private) {
  if (!is.null(datasourcename)) {
    private$.datasources <- c(datasourcename)
  } else {
    private$.datasources <- names(private$.cnt)
  }
  for (ds in private$.datasources) {
    zephyr::msg_debug(paste0("Adding tables from ", ds))
    if (!is.null(private$.cnt[[ds]])) {
      for (tbl in (private$.cnt[ds])) {
        datasets <- tbl$list_content_cnt()
        if (length(datasets) == 0) {
          zephyr::msg_debug(paste0("No data in ", ds))
        } else {
          for (domain in datasets) {
            domain_name <- dc_table_name(domain)
            variables <- tbl$tbl_cnt(domain) |>
              utils::head(0) |>
              dplyr::collect()
            table <- table_metadata$new(
              name = domain_name,
              datasource = ds,
              variables = variables
            )
            private$.tables[[paste0(ds, ".", domain_name)]] <- table
            zephyr::msg_debug(paste0(
              "Adding ",
              ds,
              ".",
              domain_name,
              " from ",
              domain
            ))
          }
        }
      }
    } else {
      zephyr::msg_debug(paste0("No datasource '", ds, "'."))
    }
  }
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
#' @param x `NULL`, a `connectors` object from `connector::connect()`, a data
#'   frame with columns `datasource`, `table_name` and `column_name`, or a
#'   `data_context` object.
#' @param call The calling environment, used in the error message.
#'
#' @return `NULL` if `x` is `NULL`, otherwise a `data_context` object.
#'
#' @noRd
as_data_context <- function(x, call = rlang::caller_env()) {
  check_data_context(x, call = call)
  if (is.null(x) || inherits(x, "data_context")) {
    return(x)
  }
  if (is.data.frame(x)) {
    # Normalise here so warnings name the caller (e.g. generate_adam_code()),
    # not initialize()
    x <- normalise_column_list(x, warn = TRUE, call = call)
    return(data_context$new(columns = x))
  }
  data_context$new(x)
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
  # A column list: validate now (cheap), build later. Warnings about ignored
  # rows come at build time, so they are shown once.
  if (is.data.frame(x)) {
    normalise_column_list(x, warn = FALSE, call = call)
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
      "{.arg data_context} must be a {.cls connectors} object, a data frame of columns, or {.code NULL}.",
      "x" = "You supplied {.obj_type_friendly {x}}.",
      "i" = "Create one with {.code connector::connect(\"_connector.yml\")}.",
      "i" = "Or pass a data frame with columns {.field datasource}, {.field table_name} and {.field column_name}."
    ),
    call = call
  )
}

# The generated code reads tables from the connectors with these names, and
# determine_available_columns() only counts tables in the source named by
# their type (classify_data_domains()).
column_list_datasources <- c("sdtm", "adam", "metadata")

#' Validate and normalise a column list
#'
#' @description
#' Checks a data frame passed as `data_context` and returns it in the shape
#' `dc_init_columns()` expects:
#' - Required columns `datasource`, `table_name`, `column_name`, matched
#'   case-insensitively (`TABLE_NAME` is fine). Other columns are dropped.
#' - Factors become character. Other types, `NA` and empty values are errors.
#'   Surrounding spaces are removed.
#' - `datasource` is lower-cased. Rows with other values than
#'   `column_list_datasources` are dropped with a warning; if no row is left,
#'   that is an error.
#' - Table names go through `dc_table_name()`. Duplicate rows are dropped.
#'
#' @param x Data frame.
#' @param warn Whether to warn about dropped rows.
#' @param call The calling environment, used in messages.
#'
#' @return A plain data frame with the three columns.
#'
#' @noRd
normalise_column_list <- function(x, warn = TRUE, call = rlang::caller_env()) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      c(
        "A column list must be a data frame.",
        "x" = "You supplied {.obj_type_friendly {x}}."
      ),
      call = call
    )
  }
  required <- c("datasource", "table_name", "column_name")
  supplied <- names(x)
  position <- match(required, tolower(supplied))
  missing <- required[is.na(position)]
  if (length(missing) > 0) {
    cli::cli_abort(
      c(
        "A column list in {.arg data_context} must have columns {.field {required}}.",
        "x" = "Missing: {.field {missing}}.",
        "i" = "You supplied columns {.field {supplied}}.",
        if (any(c("table_name", "column_name") %in% missing)) {
          c(
            "i" = paste(
              "Rename your columns, or select {.field table_name} and",
              "{.field column_name} from {.code information_schema.columns}."
            )
          )
        },
        if ("datasource" %in% missing) {
          c(
            "i" = "Add the source of each table, e.g. {.code cols$datasource <- \"sdtm\"}.",
            "i" = "Valid sources: {.val {column_list_datasources}}."
          )
        }
      ),
      call = call
    )
  }

  x <- as.data.frame(x)[position]
  names(x) <- required
  for (column in required) {
    values <- x[[column]]
    if (is.factor(values)) {
      values <- as.character(values)
    }
    if (!is.character(values)) {
      cli::cli_abort(
        c(
          "Column {.field {column}} in {.arg data_context} must be character.",
          "x" = "It is {.obj_type_friendly {values}}.",
          "i" = "Convert it with {.code as.character()}."
        ),
        call = call
      )
    }
    empty <- which(is.na(values) | trimws(values) == "")
    if (length(empty) > 0) {
      shown <- utils::head(empty, 5)
      total <- if (length(empty) > 5) {
        paste0(" (", length(empty), " in total)")
      } else {
        ""
      }
      cli::cli_abort(
        c(
          "Column {.field {column}} in {.arg data_context} must not have missing or empty values.",
          "x" = "Missing or empty in {cli::qty(length(shown))}row{?s} {.val {shown}}{total}.",
          "i" = "Remove these rows or fill in the names."
        ),
        call = call
      )
    }
    # Some drivers return CHAR columns padded with spaces ("SEX "), which
    # would never match the specifications
    x[[column]] <- trimws(values)
  }

  x$datasource <- tolower(x$datasource)
  usable <- x$datasource %in% column_list_datasources
  if (nrow(x) > 0 && !any(usable)) {
    cli::cli_abort(
      c(
        "No row in {.arg data_context} has a valid {.field datasource}.",
        "x" = "You supplied {.val {unique(x$datasource)}}.",
        "i" = "Valid sources: {.val {column_list_datasources}}."
      ),
      call = call
    )
  }
  if (warn && !all(usable)) {
    ignored <- unique(x$datasource[!usable])
    cli::cli_warn(
      c(
        "Rows in {.arg data_context} with {.field datasource} {.val {ignored}} are ignored.",
        "i" = "Valid sources: {.val {column_list_datasources}}.",
        "i" = "mighty reads tables from the connectors with these names."
      ),
      call = call
    )
  }

  x <- x[usable, , drop = FALSE]
  x$table_name <- dc_table_name(x$table_name)
  x <- unique(x)
  rownames(x) <- NULL
  x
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

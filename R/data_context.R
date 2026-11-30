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
    initialize = function(connector = NULL) {
      dc_initialize(connector, private)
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
dc_initialize <- function(connector, private) {
  private$.tables <- list()
  private$.cnt <- connector
  if (!is.null(connector)) {
    dc_init_tables(NULL, private)
  }
}

#' @noRd
dc_init_tables <- function(datasourcename, private) {
  if (!is.null(datasourcename)) {
    private$.datasources <- c(datasourcename)
  } else {
    private$.datasources <- dc_get_datasource_names(private)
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
            domain_name <- toupper(sub("\\.[^.]+$", "", domain))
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
  if (is.null(private$.cnt)) {
    return(character(0))
  }
  return(names(private$.cnt))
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
  data_context$new(x)
}

#' Check the type of the `data_context` argument
#'
#' @description
#' Checks the type only and builds nothing. Building a `data_context` queries
#' every data source and can be slow, so callers check early and build late
#' (see [as_data_context()]).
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

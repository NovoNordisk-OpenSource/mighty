#' Check Executable Status of Actions Based on Available Data
#'
#' @description
#' Evaluates each action's ability to execute by checking data dependencies
#' and updates the actions table with execution status information.
#'
#' @param actions A data.table containing action information including
#'   dependencies, output columns, and action specifications.
#' @param ui_data UI configuration data used during action processing.
#' @param data_context An R6 object of class \link{data_context} containing
#'   information on available data in a given connector object. If NULL,
#'   default execution status is applied.
#'
#' @return
#' A list with two elements:
#' \itemize{
#'   \item `actions` - Enhanced data.table with additional columns:
#'     `can_execute`, `missing_dependencies`, `removed_outputs`,
#'     `removed_depend_cols`, and `lineage`
#'   \item `available_columns` - Updated available columns after processing
#'     all actions, or NULL if data_context is NULL
#' }
#'
#' @details
#' The function processes actions sequentially, updating available data
#' after each action to reflect the cumulative effect on data availability.
#' Actions that cannot execute due to missing dependencies are flagged
#' accordingly.
#'
#' @noRd
add_check_executable_status <- function(actions, ui_data, data_context) {
  if (is.null(data_context)) {
    return(list(
      actions = add_default_execution_status(actions),
      available_columns = NULL
    ))
  }

  available_cols <- determine_available_columns(data_context)
  # Columns from the data, before outputs of actions are added
  data_cols <- available_cols
  # Columns that read steps looked for in the data and didn't find
  not_found_in_data <- list()

  # initialize actions - will be a copy of actions with modified columns
  # * depend_cols,
  # * outputs,
  # added columns
  # - can_execute,
  # - missing_dependency,
  # - removed_outputs,
  # - lineage
  actions_execute <- data.table()

  for (action_id in seq_len(nrow(actions))) {
    action <- actions[action_id]
    if (action$code_id == "mighty_read_data") {
      not_found_in_data[[
        length(not_found_in_data) + 1
      ]] <- find_missing_columns(
        parse_output_columns(action$outputs[[1]]),
        available_cols
      )
    }
    updated_action <- process_action(
      action,
      actions_execute,
      available_cols,
      ui_data
    )
    actions_execute <- rbind(actions_execute, updated_action)

    available_cols <- update_available_columns_for_action(
      updated_action,
      available_cols
    )
  }
  warn_case_mismatches(not_found_in_data, data_cols)

  validate_removed_outputs <- function(x) {
    (all(sapply(x, is.character)) || all(sapply(x, is.na)))
  }

  validate_removed_depend_cols <- function(x) {
    (length(x) == 1 && is.na(x)) ||
      (is.data.frame(x) && nrow(x) > 0)
  }

  # Apply assertions using the same pattern
  stopifnot(
    "removed_outputs contains invalid data" = all(sapply(
      actions_execute$removed_outputs,
      validate_removed_outputs
    )),
    "removed_depend_cols contains invalid data" = all(sapply(
      actions_execute$removed_depend_cols,
      validate_removed_depend_cols
    ))
  )
  return(list(actions = actions_execute, available_columns = available_cols))
}

#' Process a Single Action Based on Its Type
#'
#' @description
#' Routes actions to appropriate handlers based on their code_id, using a
#' switch statement to determine the correct processing function.
#'
#' @details
#' This function serves as a dispatcher that:
#' - Identifies the action type from the code_id field
#' - Routes to specialized handlers for known action types
#' - Falls back to generic handler for unrecognized action types
#' - Maintains consistent interface across all handler functions
#'
#' @param action Action object containing specifications to be processed,
#'   must include a code_id field for handler selection.
#' @param processed_actions Data table of previously processed actions,
#'   passed to handlers for dependency checking.
#' @param available_cols Data frame of currently available columns for
#'   validation and dependency resolution.
#' @param ui_data Optional list containing UI specifications, defaults to
#'   NULL if not provided.
#'
#' @return
#' Modified action object returned from the appropriate handler function
#' with updated execution status, dependencies, outputs, and lineage.
#'
#' @noRd
process_action <- function(
  action,
  processed_actions,
  available_cols,
  ui_data = NULL
) {
  handler <- switch(
    action$code_id,
    "mighty_read_data" = handle_read_data_action,
    "mighty_init_domain" = handle_init_domain_action,
    "mighty_filter_domain" = handle_filter_domain_action,
    "mighty_write_data" = handle_write_domain_action,
    handle_generic_action # default case
  )

  handler(action, processed_actions, available_cols, ui_data)
}

#' Handler for mighty_read_data Actions
#'
#' @description
#' Processes read data actions by validating expected outputs against available
#' source data columns and determining which columns can be successfully read.
#'
#' @details
#' This handler manages the initial data reading step by:
#' - Comparing expected output columns with available source data
#' - Identifying missing columns that cannot be read from source
#' - Setting execution status based on whether any valid outputs remain
#' - Creating detailed lineage messages about missing data impacts
#'
#' @param action Action object containing read data specifications with expected
#'   output columns.
#' @param processed_actions Data table of previously processed actions (unused
#'   in this handler).
#' @param available_cols Data frame of columns available in the source data
#'   for validation.
#' @param ui_data List containing UI specifications (unused in this handler).
#'
#' @return
#' Modified action object with updated execution status, valid outputs, removed
#' outputs, and lineage information detailing any missing source data columns.
#'
#' @noRd
handle_read_data_action <- function(
  action,
  processed_actions,
  available_cols,
  ui_data
) {
  expected_outputs <- parse_output_columns(action$outputs[[1]])
  missing_in_data <- find_missing_columns(expected_outputs, available_cols)
  valid_outputs <- expected_outputs[
    !column_name %in% missing_in_data$column_name
  ]
  removed_outputs <- find_missing_columns(expected_outputs, valid_outputs)

  valid_outputs <- paste(
    valid_outputs$domain,
    valid_outputs$column_name,
    sep = "."
  )
  removed_outputs <- paste(
    removed_outputs$domain,
    removed_outputs$column_name,
    sep = "."
  )
  if (length(removed_outputs) > 0) {
    removed_outputs <- list(prefix_with_domain(removed_outputs, action$domain))
  } else {
    removed_outputs <- NA
  }
  action$outputs <- list(valid_outputs)
  action$removed_depend_cols <- NA
  action$removed_outputs <- removed_outputs
  action$can_execute <- (length(valid_outputs) > 0)
  lineage <- ""
  if (action$can_execute && !is.na(removed_outputs)) {
    lineage <- paste(
      "Code can be executed but the following columns are not found in source data:",
      collapse_missing_dependencies(missing_in_data),
      "This impacts the following data that will be ignored:",
      collapse_missing_dependencies(parse_output_columns(removed_outputs[[1]])),
      sep = "\n"
    )
  } else if (!action$can_execute) {
    lineage <- create_lineage_message(
      "Cannot read needed base data:",
      action,
      missing_in_data
    )
  }
  action$lineage <- lineage

  action
}

#' Adjust Action Dependencies Based on Removed Outputs
#'
#' @description
#' Updates an action's dependencies and outputs after columns have been removed
#' from an upstream action.
#'
#' @param action Action object to update.
#' @param removed_cols_output Vector of removed column names (with domain prefix).
#' @param default_prefix Optional domain prefix for parsing column names.
#' @param can_execute_fallback Value to use for can_execute if outputs were removed.
#'   Defaults to checking if valid_outputs has length > 0.
#'
#' @return
#' List with updated values:
#' \itemize{
#'   \item depend_cols - Updated dependency columns
#'   \item removed_depend_cols - Missing dependencies
#'   \item removed_outputs - Removed output column names
#'   \item valid_outputs - Remaining valid outputs
#'   \item can_execute - Whether action can still execute
#' }
#'
#' @noRd
derive_updated_action_values <- function(
  action,
  removed_cols_output,
  default_prefix = NULL,
  can_execute_fallback = NULL
) {
  # Parse removed columns
  removed_cols <- if (is.null(default_prefix)) {
    parse_output_columns(removed_cols_output)
  } else {
    parse_output_columns(removed_cols_output, default_prefix = default_prefix)
  }

  # Adjust depend_cols by removing the removed columns
  depend_cols <- dplyr::anti_join(
    action$depend_cols[[1]],
    removed_cols,
    by = c("column_name", "domain", "domain_type")
  )

  # Find missing dependencies
  removed_depend_cols <- find_missing_dependencies(
    action$depend_cols[[1]],
    depend_cols
  )

  # Calculate valid outputs
  removed_outputs <- unique(removed_cols$column_name)
  valid_outputs <- setdiff(action$outputs[[1]], removed_outputs)

  # Determine if can execute
  can_execute <- if (!is.null(can_execute_fallback)) {
    can_execute_fallback
  } else {
    length(valid_outputs) > 0
  }

  list(
    depend_cols = depend_cols,
    removed_depend_cols = removed_depend_cols,
    removed_outputs = removed_outputs,
    valid_outputs = valid_outputs,
    can_execute = can_execute
  )
}

#' Handler for mighty_init_domain Actions
#'
#' @description
#' Processes init domain actions by checking dependencies against read_data
#' outputs and adjusting available columns based on missing source data.
#'
#' @details
#' This handler specifically manages the initialization of domain processing by:
#' - Checking if the corresponding read_data action had missing outputs
#' - Adjusting dependencies and outputs based on available source columns
#' - Determining if the action can execute with remaining valid outputs
#'
#' @param action Action object containing init domain specifications.
#' @param processed_actions Data table of previously processed actions, used
#'   to find the corresponding read_data action.
#' @param available_cols Data frame of currently available columns (unused
#'   in this handler).
#' @param ui_data List containing UI specifications (unused in this handler).
#'
#' @return
#' Modified action object with updated execution status, dependencies, outputs,
#' and lineage information reflecting any columns missing from source data.
#'
#' @noRd
handle_init_domain_action <- function(
  action,
  processed_actions,
  available_cols,
  ui_data
) {
  # Initialize defaults
  can_execute <- TRUE
  valid_outputs <- action$outputs[[1]]
  removed_outputs <- NA
  depend_cols <- action$depend_cols[[1]]
  removed_depend_cols <- NA

  # Check if read_data action was lacking outputs
  rda <- processed_actions[
    program_id == action$program_id & code_id == "mighty_read_data"
  ][1]
  rda_removed_outputs <- rda$removed_outputs[[1]]
  if (length(rda_removed_outputs) > 1 || !is.na(rda_removed_outputs)) {
    adjusted <- derive_updated_action_values(
      action,
      rda_removed_outputs
    )
    depend_cols <- adjusted$depend_cols
    removed_depend_cols <- adjusted$removed_depend_cols
    removed_outputs <- adjusted$removed_outputs
    valid_outputs <- adjusted$valid_outputs
    can_execute <- adjusted$can_execute
  }
  action$depend_cols <- list(depend_cols)
  action$outputs <- list(valid_outputs)
  action$removed_depend_cols <- removed_depend_cols

  # Only remove outputs if they are part of the depend cols
  if (!is.na(removed_depend_cols)) {
    action$removed_outputs <- list(prefix_with_domain(
      removed_outputs,
      action$domain
    ))
  } else {
    action$removed_outputs <- NA
  }
  action$can_execute <- can_execute
  action$lineage <- create_lineage_message(
    "The following columns are part of the specification but does not exist in source data:",
    action
  )

  action
}

#' Handler for mighty_filter_domain
#'
#' @description
#' Processes filter domain actions by checking dependencies against available
#' columns and handling cases where filtering columns are missing from source data.
#'
#' @details
#' This handler manages two scenarios:
#' - Domain-specific filters (columns without dot separation)
#' - Global filters (columns with domain prefixes)
#'
#' The function determines if a filter can execute based on whether the required
#' filtering columns are available in the processed data.
#'
#' @param action Action object containing filter domain specifications.
#' @param processed_actions Data table of previously processed actions.
#' @param available_cols Data frame of currently available columns.
#' @param ui_data List containing UI specifications including filter dependencies.
#'
#' @return
#' Modified action object with updated execution status, dependencies, outputs,
#' and lineage information.
#'
#' @noRd
handle_filter_domain_action <- function(
  action,
  processed_actions,
  available_cols,
  ui_data
) {
  # Filter domain action relies on the `outputs` of read_data action. If
  # outputs are removed in the read_data action, and filter is depending of
  # these, filter should not be executable.
  # `outputs` will be adjusted, since the `render_code` will use this column
  # for the keep variables, thus ensuring a filter can execute if missing data
  # is not used in the filter.
  #
  # adjusted to reflect the available data.
  # Two scenarios must be handled:
  # * domain specific filters
  # * global filters

  # Initialize defaults
  can_execute <- TRUE
  valid_outputs <- action$outputs[[1]]
  removed_outputs <- NA
  depend_cols <- action$depend_cols[[1]]
  removed_depend_cols <- list()
  # Check if read_data action had missing dependencies
  rda <- processed_actions[
    program_id == action$program_id & code_id == "mighty_read_data"
  ][1]
  rda_removed_outputs <- rda$removed_outputs[[1]]

  # Executable status should depend on the filtering condition:
  # If yaml spec contains a filter on a variable that is removed, filter cannot
  # execute but else it should be possible
  filtering_columns <- ui_data[[action$domain]]$init$filter_depend_cols
  # Filtering specifications are either depending on the base domains
  # (listed without dot-separation) or other domains (in which domain
  # is prefixed with a dot)
  is_base_domain_filter <- !grepl("\\.", filtering_columns)
  filtering_columns_base <- filtering_columns[is_base_domain_filter]
  filtering_columns_other <- filtering_columns[!is_base_domain_filter]
  invalid_filters <- c()

  # Removed outputs in init domain also needs to be considered as removed columns
  ida <- processed_actions[
    program_id == action$program_id &
      code_id == "mighty_init_domain"
  ][1]
  ida_removed <- ida$removed_outputs[[1]]
  if (length(ida_removed) > 1 || !is.na(ida_removed)) {
    ida_removed_outputs <- ida_removed
  } else {
    ida_removed_outputs <- list()
  }
  removed_cols <- parse_output_columns(
    union(rda_removed_outputs, ida_removed_outputs),
    default_prefix = rda$domain
  )

  if (!is.null(rda_removed_outputs) || !is.null(ida_removed_outputs)) {
    removed_outputs <- unique(removed_cols[domain == action$domain]$column_name)
  }
  if (!is.null(rda_removed_outputs) && length(filtering_columns_base)) {
    invalid_filters <- intersect(filtering_columns, removed_outputs)
  }
  if (!is.null(rda_removed_outputs) && length(filtering_columns_other)) {
    invalid_filters <- c(
      invalid_filters,
      intersect(filtering_columns, rda_removed_outputs)
    )
  }

  can_execute <- length(invalid_filters) == 0
  depend_cols <- dplyr::anti_join(
    action$depend_cols[[1]],
    removed_cols,
    by = c("column_name", "domain", "domain_type")
  )

  removed_depend_cols <- find_missing_dependencies(
    action$depend_cols[[1]],
    depend_cols
  )
  valid_outputs <- setdiff(action$outputs[[1]], removed_outputs)

  if (length(removed_outputs) == 0) {
    removed_outputs <- NA
  } else {
    removed_outputs <- list(prefix_with_domain(removed_outputs, action$domain))
  }

  action$depend_cols <- list(depend_cols)
  action$outputs <- list(valid_outputs)
  action$removed_depend_cols <- removed_depend_cols
  action$removed_outputs <- removed_outputs
  action$can_execute <- can_execute
  # Define lineage
  lineage <- ""
  if (can_execute && length(removed_outputs) > 0 && !is.na(removed_outputs)) {
    lineage <- paste(
      "Code can be executed but the following columns are not found in source data and are ignored in the filter step:",
      collapse_missing_dependencies(parse_output_columns(action$removed_outputs[[
        1
      ]])),
      sep = "\n"
    )
  } else if (!can_execute) {
    lineage <- paste(
      "Filter cannot be applied due to missing column(s):",
      paste(invalid_filters, collapse = ", ")
    )
  }
  action$lineage <- lineage

  action
}

#' Handler for _write_domain.mustache Action
#'
#' @description
#' Processes write domain actions by checking dependencies against the
#' corresponding init_domain action and adjusting outputs based on any
#' columns that were removed due to missing source data.
#'
#' @details
#' This handler manages the final data writing step by:
#' - Checking if the corresponding init_domain action had missing outputs
#' - Inheriting execution status from the init_domain action
#' - Adjusting dependencies and outputs to exclude any unavailable columns
#' - Ensuring consistency between initialization and writing phases
#'
#' @param action Action object containing write domain specifications.
#' @param processed_actions Data table of previously processed actions, used
#'   to find the corresponding init_domain action.
#' @param available_cols Data frame of currently available columns (unused
#'   in this handler).
#' @param ui_data List containing UI specifications (unused in this handler).
#'
#' @return
#' Modified action object with updated execution status, dependencies, outputs,
#' and lineage information reflecting any columns that cannot be written due
#' to missing source data.
#'
#' @noRd
handle_write_domain_action <- function(
  action,
  processed_actions,
  available_cols,
  ui_data
) {
  # Action may be impacted by previous init_domain action if columns are
  # removed due to missing data.
  # If this is the case,
  # * can_execute is set to the init_domain_action$can_execute
  # * if can_execute is true, outputs must be adjusted to remove any
  #   missing columns as identified in init_domain action.

  # Check if this action was impacted by missing data
  # Initialize defaults
  can_execute <- TRUE
  valid_outputs <- action$outputs[[1]]
  removed_outputs <- NA
  depend_cols <- action$depend_cols[[1]]
  removed_depend_cols <- NA
  # Check if init_domain action was lacking outputs. A program that reads back
  # a domain written by an earlier program has no init_domain action.
  ida <- processed_actions[
    program_id == action$program_id & code_id == "mighty_init_domain"
  ][1]
  ida_removed_outputs <- if (is.na(ida$code_id)) {
    NULL
  } else {
    ida$removed_outputs[[1]]
  }

  if (!is.null(ida_removed_outputs)) {
    adjusted <- derive_updated_action_values(
      action,
      ida_removed_outputs,
      default_prefix = ida$domain,
      can_execute_fallback = ida$can_execute
    )
    depend_cols <- adjusted$depend_cols
    removed_depend_cols <- adjusted$removed_depend_cols
    removed_outputs <- adjusted$removed_outputs
    valid_outputs <- adjusted$valid_outputs
    can_execute <- adjusted$can_execute
  }

  if (length(removed_outputs) && !is.na(removed_outputs[1])) {
    removed_outputs <- list(prefix_with_domain(removed_outputs, action$domain))
  } else {
    removed_outputs <- NA
  }
  action$depend_cols <- list(depend_cols)
  action$outputs <- list(valid_outputs)
  action$removed_depend_cols <- removed_depend_cols
  action$removed_outputs <- removed_outputs
  action$can_execute <- can_execute
  action$lineage <- create_lineage_message("Cannot write data:", action)

  action
}

#' Handler for Generic Actions (Default Case)
#'
#' @description
#' Processes generic actions by checking if all required dependencies are
#' available and determining execution status accordingly.
#'
#' @details
#' This is the default handler for actions that don't require special processing.
#' It validates dependencies against available columns and sets execution status
#' based on whether all required columns are present.
#'
#' @param action Action object containing generic action specifications.
#' @param processed_actions Data table of previously processed actions (unused
#'   in generic handler).
#' @param available_cols Data frame of currently available columns for dependency
#'   checking.
#' @param ui_data List containing UI specifications (unused in generic handler).
#'
#' @return
#' Modified action object with updated execution status, dependencies, outputs,
#' and lineage information indicating any missing dependencies.
#'
#' @noRd
handle_generic_action <- function(
  action,
  processed_actions,
  available_cols,
  ui_data
) {
  can_execute <- TRUE
  missing_dependencies <- NA
  removed_outputs <- NA
  valid_outputs <- action$outputs
  depend_cols <- action$depend_cols[[1]]

  # If dependencies are missing, action cannot execute
  if (
    !(is.null(depend_cols) || length(depend_cols) == 1 && is.na(depend_cols))
  ) {
    missing_dependencies <- find_missing_dependencies(
      depend_cols,
      available_cols
    )
    can_execute <- is.na(missing_dependencies)
  }
  if (!is.na(missing_dependencies)) {
    if (length(valid_outputs) > 0) {
      removed_outputs <- list(prefix_with_domain(
        valid_outputs[[1]],
        action$domain
      ))
    }
  }
  action$outputs <- valid_outputs
  action$removed_depend_cols <- NA
  action$removed_outputs <- removed_outputs
  action$can_execute <- can_execute

  action$lineage <- create_lineage_message(
    "Cannot execute code that is depending on:",
    action,
    missing_dependencies[[1]],
    TRUE
  )
  action
}

# ============================================================================
# HELPER FUNCTIONS FOR COLUMN OPERATIONS
# ============================================================================

#' Parse Output Columns from Dot-Separated Format
#'
#' @description
#' Converts dot-separated column specifications into a structured data table
#' with domain, domain type, and column name information.
#'
#' @details
#' Handles column specifications in the format "domain.column_name" by splitting
#' on the dot separator and classifying domains. If no domain prefix is present,
#' uses the default_prefix parameter.
#'
#' @param outputs Character vector of column specifications, potentially in
#'   dot-separated format (e.g., "ADSL.USUBJID").
#' @param default_prefix Character string to use as domain prefix when columns
#'   don't contain explicit domain specification.
#'
#' @return
#' Data table with columns: domain_type, domain, and column_name. Returns
#' empty data table if outputs is NULL, empty, or contains only NA values.
#' @noRd
parse_output_columns <- function(outputs, default_prefix = "") {
  if (
    is.null(outputs) ||
      length(outputs) == 0 ||
      (length(outputs) == 1 && is.na(outputs))
  ) {
    return(data.table(
      domain_type = character(),
      domain = character(),
      column_name = character()
    ))
  }
  outputs <- prefix_with_domain(outputs, default_prefix)
  split_result <- tstrsplit(outputs, "\\.")
  domain <- split_result[[1]]
  domain_type <- sapply(domain, \(x) classify_data_domains(x))
  data.table(
    domain_type = domain_type,
    domain = domain,
    column_name = split_result[[2]]
  )
}

#' Domains whose columns the specifications can use from the data
#'
#' @description
#' The tables `data_context` must look at; other tables are never queried.
#' Available columns are only looked up for the domains in `depend_cols` and
#' in the outputs of read steps (`find_missing_dependencies()`,
#' `find_missing_columns()`), and for the domain being written
#' (`params_write_domain_code()` uses the data columns of `.self`).
#'
#' All `depend_cols` count, not only the read outputs: the first program of a
#' domain drops its own domain from its read step, but its actions can still
#' match that domain's columns in the data.
#'
#' @param actions Actions after `add_read_data_actions()`.
#'
#' @return Unique upper-case domain names, without `NA` or empty names.
#'
#' @noRd
needed_domains <- function(actions) {
  depend_cols <- Filter(is.data.frame, actions$depend_cols)
  read_outputs <- actions$outputs[actions$code_id == "mighty_read_data"]
  domains <- c(
    actions$domain,
    unlist(lapply(depend_cols, \(x) x$domain)),
    unlist(lapply(read_outputs, \(x) parse_output_columns(x)$domain))
  )
  domains <- toupper(trimws(as.character(domains)))
  unique(domains[!is.na(domains) & nzchar(domains)])
}

#' Prefix Output Columns with Domain Name
#'
#' @description
#' Adds domain prefix to column names that don't already contain a dot separator,
#' creating standardized dot-separated column specifications.
#'
#' @details
#' Checks each column name for the presence of a dot separator. If no dot is
#' found, prefixes the column with the specified domain name. Columns already
#' containing dots are returned unchanged.
#'
#' @param column Character vector of column names to potentially prefix.
#' @param domain Character string specifying the domain name to use as prefix.
#'
#' @return
#' Character vector with domain-prefixed column names in the format
#' "domain.column_name" for columns that didn't already contain dots.
#' @noRd
prefix_with_domain <- function(column, domain) {
  ifelse(
    grepl(".", column, fixed = TRUE),
    column,
    paste(domain, column, sep = ".")
  )
}

#' Find Columns That Are Missing from Available Columns
#'
#' @description
#' Identifies columns that are needed but not present in the available columns
#' by comparing domain and column name combinations.
#'
#' @param needed_outputs Data frame with columns "column_name" and "domain"
#'   representing required columns.
#' @param available_cols Data frame with columns "column_name" and "domain"
#'   representing available columns.
#'
#' @return
#' Data frame containing the missing columns with "column_name" and "domain" columns.
#' @noRd
find_missing_columns <- function(needed_outputs, available_cols) {
  needed_outputs |>
    dplyr::anti_join(available_cols, by = c("column_name", "domain"))
}

#' Find Missing Dependencies
#'
#' @description
#' Identifies dependency columns that are required but not available by comparing
#' domain type, domain, and column name combinations.
#'
#' @param depend_cols Data frame with columns "column_name", "domain", and
#'   "domain_type" representing required dependency columns.
#' @param available_cols Data frame with columns "column_name", "domain", and
#'   "domain_type" representing available columns.
#'
#' @return
#' List containing a data frame of missing dependencies with columns ordered as
#' "domain_type", "domain", "column_name", or NA if no dependencies are missing
#' or input is invalid.
#'
#' @noRd
find_missing_dependencies <- function(depend_cols, available_cols) {
  if (!is.data.table(depend_cols)) {
    return(NA)
  }

  missing_dependencies <- depend_cols |>
    dplyr::anti_join(
      available_cols,
      by = c("column_name", "domain", "domain_type")
    ) |>
    # ensure re-ordering of columns such that they can be reported by domain_type, domain, column_name
    dplyr::select(domain_type, domain, column_name)
  if (nrow(missing_dependencies) > 0) {
    return(list(missing_dependencies))
  } else {
    return(NA)
  }
}

# ============================================================================
# FUNCTIONS FOR UPDATING AVAILABLE COLUMNS
# ============================================================================

#' Update Available Columns After Action Execution
#'
#' @description
#' Updates the available columns list by adding output columns from an executed
#' action, with special handling for data reading operations.
#'
#' @param action Action object containing execution status, outputs, domain, and code_id.
#' @param available_cols Data frame with columns "column_name", "domain", and
#'   "domain_type" representing currently available columns.
#'
#' @return
#' Updated data frame of available columns including new outputs if the action
#' can execute, otherwise returns the original available_cols unchanged.
#' @noRd
update_available_columns_for_action <- function(action, available_cols) {
  # Handle case where outputs is NA or NULL
  if (
    action$code_id == "mighty_read_data" ||
      is.null(action$outputs[[1]]) ||
      (length(action$outputs[[1]]) == 1 && is.na(action$outputs[[1]]))
  ) {
    return(available_cols)
  }
  if (action$can_execute) {
    output_cols <- data.frame(
      column_name = action$outputs[[1]],
      domain = action$domain,
      domain_type = classify_data_domains(action$domain)
    )
    return(unique(rbind(available_cols, output_cols)))
  }
  return(available_cols)
}

# ============================================================================
# UTILITY FUNCTIONS
# ============================================================================

#' Create Lineage Message for Missing Dependencies
#'
#' @description
#' Generates a formatted error message for actions that cannot execute due to
#' missing dependencies.
#'
#' @param message Base error message to display.
#' @param action Action object containing execution status and dependency information.
#' @param dependencies Optional vector of missing dependencies to override action's dependencies.
#' @param report_missing_outputs Logical, whether to include missing output columns
#'   in the message (default FALSE).
#'
#' @return
#' Character string containing the formatted lineage message, or empty string
#' if action can execute.
#'
#' @noRd
create_lineage_message <- function(
  message,
  action,
  dependencies = NULL,
  report_missing_outputs = FALSE
) {
  if (!action$can_execute) {
    if (is.null(dependencies)) {
      c <- collapse_missing_dependencies(action$removed_depend_cols[[1]])
    } else {
      c <- collapse_missing_dependencies(dependencies)
    }
    missing_outputs <-
      ifelse(
        report_missing_outputs,
        paste(
          "The following columns cannot be created: ",
          collapse_missing_dependencies(parse_output_columns(
            action$removed_outputs[[1]],
            action$domain
          )),
          sep = "\n"
        ),
        ""
      )
    return(paste(message, c, missing_outputs, sep = "\n"))
  }
  return("")
}

collapse_missing_dependencies <- function(removed_data) {
  paste(apply(removed_data, 1, paste, collapse = "."), collapse = ", ")
}

#' Add Default Execution Status to Actions
#'
#' @description
#' Sets default execution status for all actions when no data context is available.
#'
#' @param actions A data.table containing action information.
#'
#' @return
#' A copy of the input data.table with added columns describing execution status.
#' `missing_dependency` (NA), `lineage` (""), and `removed_outputs` ("").
#' @noRd
add_default_execution_status <- function(actions) {
  actions_execute <- copy(actions)
  actions_execute$can_execute <- TRUE
  actions_execute$missing_dependency <- list(NA)
  actions_execute$lineage <- ""
  actions_execute$removed_outputs <- list(c(""))
  return(actions_execute)
}

#' Determine available columns from data context
#'
#' @description
#' One row per available column. Also reports which tables were skipped and
#' why (`zephyr::msg_info()`, silenced with
#' `options(mighty.verbosity_level = "quiet")`), and a one-line summary at
#' debug level.
#'
#' @noRd
determine_available_columns <- function(data_context) {
  datasources <- data_context$get_datasource_names()
  blocks <- list(data.frame(
    column_name = character(),
    domain = character(),
    domain_type = character()
  ))
  invalid_name <- character(0)
  wrong_source <- character(0)

  for (datasource in datasources) {
    for (domain in data_context$get_tables(datasource)) {
      table <- paste0(datasource, ".", domain$name)
      # The generated code reads each table from the source named by its type
      # (cnt$sdtm, cnt$adam, cnt$metadata), so only count tables that are in
      # that source. Other tables, and names without a type, are skipped.
      if (!is_valid_domain_name(domain$name)) {
        invalid_name <- c(invalid_name, table)
        next
      }
      if (!identical(classify_data_domains(domain$name), datasource)) {
        wrong_source <- c(wrong_source, table)
        next
      }
      column_name <- names(domain$variables)
      blocks[[length(blocks) + 1]] <- data.frame(
        column_name = column_name,
        domain = rep(domain$name, length(column_name)),
        domain_type = rep(datasource, length(column_name))
      )
    }
  }
  available_cols <- do.call(rbind, blocks)
  rownames(available_cols) <- NULL

  report_available_columns(
    datasources,
    available_cols,
    invalid_name,
    wrong_source
  )
  available_cols
}

#' Report what the data context makes available
#' @noRd
report_available_columns <- function(
  datasources,
  available_cols,
  invalid_name,
  wrong_source
) {
  n_sources <- length(datasources)
  n_tables <- nrow(unique(available_cols[c("domain", "domain_type")]))
  n_columns <- nrow(available_cols)
  # Debug only, so existing connector users see no new output unless a table
  # is skipped
  zephyr::msg_debug(
    "Data context: {n_sources} source{?s}, {n_tables} table{?s}, {n_columns} column{?s} available."
  )
  if (length(invalid_name) > 0) {
    examples <- cli::cli_vec(invalid_name, list("vec-trunc" = 5))
    zephyr::msg_info(
      "Skipped {length(invalid_name)} table{?s} whose name{?s} {?is/are} not a valid domain name: {.val {examples}}."
    )
  }
  if (length(wrong_source) > 0) {
    examples <- cli::cli_vec(wrong_source, list("vec-trunc" = 5))
    zephyr::msg_info(
      paste0(
        "Skipped {length(wrong_source)} table{?s} not in the source named by ",
        "{?its/their} type (sdtm, adam, metadata): {.val {examples}}."
      )
    )
  }
  invisible()
}

#' Warn about required columns that differ only in case
#'
#' @description
#' Columns are matched case-sensitively, so a source that returns `sex` while
#' the specification needs `SEX` makes the column look missing, and programs
#' get commented out without an error. This warns when a column a read step
#' did not find is in the data with different case.
#'
#' Only columns that read steps look up in the data are checked, so columns
#' the specifications derive themselves (e.g. ADSL columns, when an older ADSL
#' with lower-case names is in the adam source) don't cause false warnings.
#'
#' @param needed_cols List of data frames with `domain` and `column_name`:
#'   columns read steps did not find (`find_missing_columns()` at the time
#'   each read step is checked).
#' @param available_cols Columns in the data: the output of
#'   `determine_available_columns()`.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
warn_case_mismatches <- function(needed_cols, available_cols) {
  needed_cols <- Filter(is.data.frame, needed_cols)
  if (length(needed_cols) == 0 || nrow(available_cols) == 0) {
    return(invisible())
  }
  required <- unique(do.call(
    rbind,
    lapply(needed_cols, \(x) as.data.frame(x)[c("domain", "column_name")])
  ))
  required <- required[!is.na(required$domain) & !is.na(required$column_name), ]

  available_key <- paste(
    available_cols$domain,
    available_cols$column_name,
    sep = "."
  )
  required_key <- paste(required$domain, required$column_name, sep = ".")
  missing <- required_key[!required_key %in% available_key]
  match_index <- match(toupper(missing), toupper(available_key))
  found <- !is.na(match_index)
  if (!any(found)) {
    return(invisible())
  }

  examples <- paste0(
    missing[found],
    " (data has ",
    available_key[match_index[found]],
    ")"
  )
  examples <- cli::cli_vec(examples, list("vec-trunc" = 5))
  cli::cli_warn(
    c(
      paste0(
        "{length(examples)} column{?s} the programs read {?is/are} available only with ",
        "different upper/lower case, so {?it is/they are} treated as missing."
      ),
      "x" = "{examples}.",
      "i" = "Names are matched case-sensitively. Check the case of the names your data source returns."
    ),
    call = NULL
  )
  invisible()
}

#' Generate Complete Set of ADaM Programs
#'
#' This function orchestrates the complete workflow for generating ADaM (Analysis
#' Data Model) programs from ADaM specifications and trial metadata.
#' It processes specifications, validates dependencies, creates action sequences, and
#' renders executable R code for ADaM dataset creation.
#'
#' @param adam_specifications Either a character string or a
#'   [mighty.metadata::mighty_study()] object.
#'   A character string is the directory path containing ADaM specification
#'   YAML files (one per domain) and optionally a `_mighty.yml` framework
#'   configuration file with external dataset definitions and keys. It is read
#'   with [mighty.metadata::mighty_study()].
#' @param path_connector_config Character string. File path to the connector
#'   configuration file. Defaults to `"_connector.yml"`, the same default as
#'   `connector::connect()`.
#'   This path is inserted exactly as written into the generated programs
#'   (no validation or transformation is performed). The generated programs
#'   use this path to connect to data when they execute, so a relative path
#'   is resolved from the working directory of the program at that time.
#'   Mighty itself does not read or validate the connector configuration file.
#'   Prefix with `!expr ` to embed an R expression that is evaluated at
#'   runtime by the generated program (e.g., `'!expr here::here("_connector.yml")'`).
#' @param check_cross_domain_adam_dependencies Logical. If `TRUE` (default),
#'   validates dependencies across different ADaM domains. If `FALSE`, only
#'   validates dependencies within individual domains.
#' @param data_context Optional. A `connectors` object from
#'   `connector::connect()`, used to check which SDTM and metadata tables and
#'   columns exist. mighty reads only table and column names, not values. When
#'   supplied, steps in `executable_programs` that can't run with the available
#'   data are commented out. If `NULL` (default), no data availability check is
#'   done, all programs are considered executable, and `executable_programs`
#'   matches `programs`.
#'
#'   Instead of a `connectors` object, you can pass a data frame with one row
#'   per column and the columns `datasource`, `table_name` and `column_name`,
#'   for example from a database's `information_schema`. This is much faster
#'   for databases with many tables, because mighty doesn't query each table.
#'   `datasource` must be `"sdtm"`, `"adam"` or `"metadata"`; rows with other
#'   values are ignored with a warning. Table names are matched in any case,
#'   column names must match the specifications' case.
#' @return A named list containing the complete ADaM program generation results:
#'   \describe{
#'     \item{programs}{Named list of complete R programs, one per run of a domain (a domain is split
#'       into several programs when it depends on a domain that depends on it). Each element
#'       is a character string containing a fully executable R script. Programs include all
#'       dependency-ordered actions and are ready to execute independently.
#'       Names are prefixed with the required execution order.}
#'     \item{program_sequence}{*For debugging only*. Data.table containing the complete action sequence with fully
#'       rendered R code for all programs. Each row represents a single action with action
#'       metadata. Actions are ordered by dependency requirements within each domain. This
#'       provides a detailed view of the execution plan before compilation into complete programs.}
#'     \item{executable_programs}{Named list of programs that can be executed with the currently
#'       available data (as found through `data_context`). Structure identical to `programs`, but
#'       steps whose input data is missing are commented out, with a comment above each saying which
#'       data is missing. If `data_context` is `NULL`, this will match `programs`. Used to identify
#'       which ADaM derivations can be generated given the current data availability.}
#'     \item{executable_program_sequence}{*For debugging only*. Data.table containing the action sequence for executable
#'       programs only. Structure similar to `program_sequence` but filtered to include only actions
#'       from code that can be executed with available data. Provides visibility into which
#'       specific transformations will run when executing the available programs.}
#'     \item{edges}{*For debugging only*. Data.table defining the dependency graph between actions.
#'       Contains columns `parent_node` and `node_id`, representing directed edges where parent
#'       actions must execute before child actions. Edges are created from both column dependencies
#'       (when one action produces a column another action consumes) and row dependencies
#'       (explicit row-level operations). Includes synthetic edges connecting actions with no
#'       dependencies to domain initialization actions. Self-referential edges are removed.
#'       Used for debugging action execution order and dependency resolution.}
#'     \item{actions}{*For debugging only*. Data.table containing base action configurations
#'       before code rendering and program organization. Each row represents a single action with
#'       columns: `node_id` (unique action identifier), `domain` (ADaM domain name), `code_id`
#'       (reference to code component or NA), `type` (action type: col_copy, col_rename, col_mutate,
#'       col_echo, col_compute, row_compute, init_domain, or filter_domain), `outputs` (list column of
#'       character vectors showing columns produced), `depend_cols` (nested data.table with
#'       column_name, domain, and domain_type showing column dependencies), `depend_rows` (list
#'       of node_ids this action depends on for row operations), and `parameters` (named list of
#'       user-provided parameters). Reflects the internal action data model before execution
#'       ordering. Used for debugging action setup and dependency validation.}
#'     \item{rendered_components}{*For debugging only*. Named list of code components that were successfully
#'       rendered using Mustache templates during the generation process. Each element contains
#'       the rendered R code for a specific component (e.g., derivation functions). Component
#'       names correspond to `code_id` values referenced in the action specifications. Used for
#'       inspecting how template parameters were resolved and for debugging component rendering.}
#'   }
#'
#' @details
#' The function executes the following workflow:
#' \enumerate{
#'   \item Reads and validates ADaM specifications and trial metadata
#'   \item Sets up initial action configurations with dependency validation
#'   \item Adds domain initialization, filtering, and data reading actions
#'   \item Creates dependency graph and organizes actions in execution order
#'   \item Adds data writing actions and checks executable status
#'   \item Renders R code for both complete and executable program sets
#'   \item Compiles individual actions into complete, runnable programs
#' }
#'
#' Each generated program includes all necessary data transformations, derivations,
#' and output operations for creating a specific ADaM dataset according to the
#' provided specifications.
#'
#' @section File requirements:
#' \itemize{
#'   \item ADaM specification file must be a valid YAML file with ADaM
#'     specifications following the schema defined in mighty.metadata
#'   \item Trial metadata file must contain valid study configuration
#'   \item Connector configuration file path must be valid for the generated
#'     programs to execute
#' }
#'
#' @section Error handling:
#' The function will stop execution if:
#' \itemize{
#'   \item ADaM specifications or trial metadata files cannot be read or are
#'     invalid
#'   \item Dependency validation fails (missing required columns)
#'   \item Trial configuration is malformed
#' }
#'
#' @examplesIf interactive()
#' # The example study fetches components from GitHub
#' local({
#'   old_wd <- setwd(system.file("examples", "get_started", package = "mighty"))
#'   on.exit(setwd(old_wd))
#'
#'   result <- generate_adam_code(adam_specifications = "study_dir")
#'
#'   # Print the generated ADSL program
#'   cat(result$programs$`1_ADSL`, sep = "\n")
#' })
#'
#' @importFrom data.table := .I .N .SD as.data.table copy data.table fifelse is.data.table rbindlist rleid
#' @importFrom data.table setcolorder setkey setnames setorder tstrsplit uniqueN
#' @export
generate_adam_code <- S7::new_generic(
  name = "generate_adam_code",
  dispatch_args = "adam_specifications",
  fun = function(
    adam_specifications,
    path_connector_config = "_connector.yml",
    check_cross_domain_adam_dependencies = TRUE,
    data_context = NULL
  ) {
    S7::S7_dispatch()
  }
)

#' @noRd
S7::method(generate_adam_code, S7::class_character) <- function(
  adam_specifications,
  path_connector_config = "_connector.yml",
  check_cross_domain_adam_dependencies = TRUE,
  data_context = NULL
) {
  generate_adam_code_folder(
    folder = adam_specifications,
    path_connector_config = path_connector_config,
    check_cross_domain_adam_dependencies = check_cross_domain_adam_dependencies,
    data_context = data_context
  )
}

#' @noRd
S7::method(generate_adam_code, mighty.metadata::mighty_study) <- function(
  adam_specifications,
  path_connector_config = "_connector.yml",
  check_cross_domain_adam_dependencies = TRUE,
  data_context = NULL
) {
  generate_adam_code_study(
    study = adam_specifications,
    path_connector_config = path_connector_config,
    check_cross_domain_adam_dependencies = check_cross_domain_adam_dependencies,
    data_context = data_context
  )
}

#' @noRd
generate_adam_code_folder <- function(
  folder,
  path_connector_config,
  check_cross_domain_adam_dependencies,
  data_context
) {
  study <- mighty.metadata::mighty_study(folder)

  generate_adam_code(
    adam_specifications = study,
    path_connector_config = path_connector_config,
    check_cross_domain_adam_dependencies = check_cross_domain_adam_dependencies,
    data_context = data_context
  )
}

#' @noRd
generate_adam_code_study <- function(
  study,
  path_connector_config,
  check_cross_domain_adam_dependencies,
  data_context
) {
  # Check the data_context type now, but build it only just before it is used
  # (see add_check_executable_status() below). The build queries every data
  # source and can take minutes, so spec errors must not wait for it.
  # Errors name the exported function, not this internal one.
  check_data_context(data_context, call = quote(generate_adam_code()))
  repos <- mighty.component::mighty_repos(repos = study@mighty$repos)
  ui_yml <- study |>
    purrr::imap(process_adam_domain)

  domain_keys <- collate_primary_keys(
    ui_yml,
    study@mighty$external_data
  )
  ui_init <- purrr::list_transpose(ui_yml)[["init"]]
  ui_init_t <- purrr::list_transpose(ui_init, simplify = FALSE)

  # Prepare the initial internal nodes data model
  actions_configuration <- setup_actions(
    ui_yml = ui_yml,
    ui_init_t = ui_init_t,
    check_cross_domain_adam_dependencies,
    domain_keys,
    repos = repos
  )

  actions_01_base <- actions_configuration$actions

  filter_depend_cols <- ui_init_t$filter_depend_cols
  filter_domain <- ui_init_t$filter_domain

  actions_02_init <- add_initialize_domain_actions(
    actions_01_base,
    ui_init,
    filter_domain
  )
  actions_03_filter <- add_filter_domain_actions(
    actions_02_init,
    filter_depend_cols,
    filter_domain,
    domain_keys
  )
  edges <- make_edges(actions_03_filter, base_domains = ui_init_t$base_domains)
  actions_04_org <- organize_actions(actions_03_filter, edges)
  actions_05_read <- add_read_data_actions(actions_04_org)
  actions_06_write <- add_write_data_actions(actions_05_read)
  data_context <- as_data_context(
    data_context,
    call = quote(generate_adam_code())
  )
  actions_07_check <- add_check_executable_status(
    actions_06_write,
    ui_yml,
    data_context
  )
  # Create programs
  actions_08_code <- render_code(
    actions = actions_06_write,
    domain_keys = domain_keys,
    ui_data = ui_yml,
    path_connector_config = path_connector_config,
    repos = repos
  )
  actions_08_available_data <- render_code(
    actions = actions_07_check$actions,
    domain_keys = domain_keys,
    ui_data = ui_yml,
    path_connector_config = path_connector_config,
    available_data = actions_07_check$available_columns,
    repos = repos
  )
  return(
    list(
      programs = compile_into_programs(actions_08_code),
      program_sequence = actions_08_code,
      executable_programs = compile_into_programs(actions_08_available_data),
      executable_program_sequence = actions_07_check$actions,
      edges = edges,
      actions = actions_configuration$actions,
      rendered_components = actions_configuration$code_components_rendered
    )
  )
}

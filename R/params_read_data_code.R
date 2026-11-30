#' Generate Parameters for External Data Reading Code
#'
#' Prepares template parameters for generating R code that reads external
#'  data sets and selects required columns based on payload specifications.
#'
#' @param payload Character vector. Variable specifications in "domain.variable"
#'   format (e.g., c("DM.USUBJID", "VS.VSTESTCD", "ADSL.AGE")).
#' @param domain Character. Target ADaM domain name for self-reference detection.
#' @param path_connector_config Character string. File path to the connector
#'   configuration file (e.g., `_connector.yml`). This path is embedded
#'   verbatim into the generated programs.
#'   Prefix with `!expr ` to embed an R expression that is evaluated at
#'   runtime by the generated program (e.g., `'!expr here::here("_connector.yml")'`).
#' @param available_data Optional data frame from `determine_available_columns()`
#'   (with columns `domain` and `datasource`). Used to read each table from the
#'   connector source it was found in. `NULL` means no data context was given.
#' @param study_domains Optional character vector of the domains built by the
#'   study. These are always read from the source named by their type
#'   (`"adam"`), because that is where the generated programs write them.
#'
#' @return Named list with template parameters:
#'   \describe{
#'     \item{connector_path_expr}{Character. An R code expression that evaluates
#'       to the connector config file path. Either a quoted literal path or an
#'       R expression.}
#'     \item{domains}{List. Domain specifications with elements:
#'       \code{is_current_domain}, \code{domain_name}, \code{data_type}, \code{keep_vars}}
#'   }
#'
#' @details
#' Processes payload by:
#' \itemize{
#'   \item Parsing "domain.variable" specifications
#'   \item Classifying domains using `classify_data_domains()`
#'   \item Choosing the connector source to read each domain from, see
#'     `resolve_datasource()`
#'   \item Grouping variables by domain with uppercase formatting
#'   \item Detecting self-domain references for template optimization
#' }
#'
#' Generated code typically follows this pattern:
#' \preformatted{
#' DM <- cnt$sdtm$read_cnt(tolower('DM')) |>
#'   dplyr::select(AGE, SEX, USUBJID)
#' }
#' @noRd
params_read_data_code <- function(
  payload,
  domain,
  path_connector_config,
  available_data = NULL,
  study_domains = NULL
) {
  # Whisker template

  v <- strsplit(payload, "\\.")
  payload_dt <- data.table(
    column_name = sapply(v, `[`, 2),
    domain = sapply(v, `[`, 1)
  )
  payload_dt[["domain_type"]] <- classify_data_domains(payload_dt$domain)

  # Prepare template data
  by_domain <- split(payload_dt, by = "domain")

  connector_path_expr <- make_connector_path_expr(path_connector_config)

  return(list(
    connector_path_expr = connector_path_expr,
    domains = purrr::imap(
      by_domain,
      prepare_domain_data,
      .self = domain,
      available_data = available_data,
      study_domains = study_domains
    ) |>
      unname()
  ))
}

#' Build connector path expression
#'
#' Converts a `path_connector_config` value into an R code string that resolves
#' the connector config file path. Supports `!expr ` prefix for runtime
#' expressions and plain file paths.
#'
#' @param path_connector_config Character string. File path or
#'   `!expr `-prefixed R expression.
#'
#' @return Character string. An R expression as code that evaluates to the
#'   connector config file path.
#' @noRd
make_connector_path_expr <- function(path_connector_config) {
  if (!nzchar(path_connector_config)) {
    cli::cli_abort(
      "{.arg path_connector_config} must be a non-empty file path."
    )
  }

  if (startsWith(path_connector_config, "!expr ")) {
    sub("^!expr ", "", path_connector_config)
  } else {
    paste0('"', gsub("\\\\", "/", path_connector_config), '"')
  }
}

#' Prepare Domain-Specific Data Reading Parameters
#'
#' Helper function that formats domain variables for data reading templates.
#' Called internally by `params_read_data_code()` for each domain.
#'
#' @param domain_data data.table with column_name and domain_type columns.
#' @param domain_name Character. Source domain name.
#' @param .self Character. Target domain for self-reference detection.
#' @inheritParams params_read_data_code
#'
#' @return Named list with domain reading specifications:
#'   \code{is_current_domain}, \code{domain_name}, \code{data_type} (the
#'   connector source to read from), and \code{keep_vars} (character vector of
#'   column names).
#' @noRd
prepare_domain_data <- function(
  domain_data,
  domain_name,
  .self,
  available_data = NULL,
  study_domains = NULL
) {
  keep_vars <- domain_data[["column_name"]] |>
    toupper() |>
    unique() |>
    sort()

  datasource <- resolve_datasource(
    domain_name = domain_name,
    domain_type = domain_data$domain_type[[1]],
    available_data = available_data,
    study_domains = study_domains
  )

  list(
    is_current_domain = domain_name == .self,
    domain_name = domain_name,
    data_type = quote_datasource_name(datasource),
    keep_vars = keep_vars
  )
}

#' Choose the connector source to read a domain from
#'
#' @description
#' The type of a domain (`"sdtm"`, `"adam"`, `"metadata"`) always comes from
#' its name prefix. The connector source it is read from is chosen as follows:
#'
#' 1. Domains built by the study are read from the source named by their type.
#'    The generated programs write them there.
#' 2. Otherwise, if the data context has the table, it is read from the source
#'    it was found in. If it was found in several sources, the source named by
#'    its type is preferred, then the first source in data context order.
#' 3. Otherwise (no data context, or table not found), the source named by its
#'    type is used.
#'
#' @param domain_name Character. Domain name, uppercase.
#' @param domain_type Character. Type from `classify_data_domains()`.
#' @inheritParams params_read_data_code
#'
#' @return Character. Name of the connector source.
#' @noRd
resolve_datasource <- function(
  domain_name,
  domain_type,
  available_data = NULL,
  study_domains = NULL
) {
  if (is.null(available_data) || domain_name %in% study_domains) {
    return(domain_type)
  }

  found <- available_data$datasource[available_data$domain == domain_name]
  found <- unique(found[!is.na(found)])

  if (length(found) == 0L || domain_type %in% found) {
    return(domain_type)
  }
  found[[1]]
}

#' Quote a connector source name for use after `$`
#'
#' The read template inserts the source name as `cnt$<name>`. Names that are
#' not syntactic R names (e.g. `my-sdtm`) are wrapped in backticks.
#'
#' @param x Character. Connector source name.
#' @return Character. `x`, wrapped in backticks if needed.
#' @noRd
quote_datasource_name <- function(x) {
  if (is.na(x) || make.names(x) == x) {
    return(x)
  }
  paste0("`", x, "`")
}

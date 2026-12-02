#' Access files in the current app
#'
#' NOTE: If you manually change your package name in the DESCRIPTION,
#' don't forget to change it here too, and in the config file.
#' For a safer name change mechanism, use the `golem::set_golem_name()` function.
#'
#' @param ... character vectors, specifying subdirectory and file(s)
#' within your package. The default, none, returns the root of the app.
#'
#' @noRd
app_sys <- function(...) {
  system.file(..., package = "clinsight")
}


#' Read App Config
#'
#' @param value Value to retrieve from the config file.
#' @param config GOLEM_CONFIG_ACTIVE value. If unset, R_CONFIG_ACTIVE. If unset,
#'   "default".
#' @param use_parent Logical, scan the parent directory for config file.
#' @param file Location of the config file. Can be set with the option
#'   'CONFIG_PATH' so that a study-specific config.yml file can be provided at
#'   runtime, without rebuilding the application's package from source.
#'
#' @noRd
get_golem_config <- function(
  value,
  config = Sys.getenv(
    "GOLEM_CONFIG_ACTIVE",
    Sys.getenv(
      "R_CONFIG_ACTIVE",
      "default"
    )
  ),
  use_parent = TRUE,
 file = custom_config_path()
) {
  config::get(
    value = value,
    config = config,
    file = file,
    use_parent = use_parent
  )
}

#' Get the default state of a timeline switch
#'
#' Reads the default state of the timeline switch from the config
#' (`show_timeline_common_forms` or `show_timeline_study_forms`). Falls back to
#' showing the timeline for common forms and hiding it for study forms if the
#' config value is not set.
#'
#' @param form_type Character, either `"common_forms"` or `"study_forms"`.
#' @param ... Other arguments passed to [get_golem_config()].
#'
#' @return A logical of length one.
#' @noRd
get_timeline_default <- function(
    form_type = c("common_forms", "study_forms"), 
    ...
){
  form_type <- match.arg(form_type)
  config_name <- paste0("show_timeline_", form_type)
  fallback <- form_type == "common_forms"
  value <- get_golem_config(config_name, ...)
  if (is.null(value)) return(fallback)
  if (!is.logical(value) || length(value) != 1 || is.na(value)) {
    warning(
      "Config value '", config_name, "' should be TRUE or FALSE. ", 
      "Using the default (", fallback, ") instead."
    )
    return(fallback)
  }
  value
}

#' Create a skeleton _targets.R file for CMOR research projects
#'
#' This function creates a skeleton _targets.R file.
#'
#' @param data List of variables used by `targets` template.
#'
#' @export
use_targets_template <- function(data) {
  template <- system.file(
    "templates",
    "targets",
    package = "projectsetup",
    mustWork = TRUE
  )

  template_out <- whisker::whisker.render(readLines(template), data)
  writeLines(template_out, "_targets.R")

  cli_alert_success("Template _targets.R file created")

  invisible(TRUE)
}

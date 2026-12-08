#' Create a research project using the CMOR project templates
#'
#' These function creates an R project, adds a basic README,
#'     initialises our standard research project directory structure and
#'     template files, and creates a git repository with an initial commit.
#'
#' @param path Path to the new project.
#' @param git Logical (default = `TRUE`). Whether to create a git
#'     repository.
#' @param raw_data_in_git Logical (default = `TRUE`). If FALSE, data in the
#'     `data/raw_data/` directory will be excluded from the git repository.
#' @param github Logical. If `TRUE` (the default), create a GitHub
#'     repository and push the initial commit to GitHub.
#' @param private Logical. If `TRUE` (the default), a private GitHub
#'     repository will be created; otherwise, the repository will be publicly
#'     accessible. Ignored if `github = FALSE`.
#' @param organisation (Optional) Passed to `usethis::use_github()` to
#'     create the repo under this organisation instead of the login associated
#'     with the discovered GitHub token.
#' @param renv Logical. If `TRUE`, renv will be initialised in the
#'     new project. Only one of `renv` or `rig` can be `TRUE`.
#' @param rig Logical. If `TRUE` (the default), `rig proj init` will be called
#'     in the new project.
#' @param rstudio If `TRUE`, makes the new project into an RStudio
#'     Project.
#' @param open If `TRUE`, activates the new project in a new RStudio
#'     session.
#' @param packages Character vector of packages to set as default in targets
#'     pipeline.
#' @param overwrite Logical. Whether to overwrite an existing project folder.
#'     Default is `FALSE`.
#'
#' @export
create_research_project <- function(
  path,
  git = TRUE,
  raw_data_in_git = TRUE,
  github = TRUE,
  private = TRUE,
  organisation = NULL,
  renv = FALSE,
  rig = TRUE,
  rstudio = rstudioapi::isAvailable(),
  open = rlang::is_interactive(),
  packages = c("fastverse", "stringx", "tinyplot"),
  overwrite = FALSE
) {
  if (dir.exists(path) && !overwrite) {
    cli::cli_abort(c(
      x = "The folder {.path {path}} already exists",
      i = "If you are sure you want to use this existing directory, pass {.arg overwrite = TRUE}",
      i = "Otherwise, please specify a new directory to create for this project"
    ))
  }
  if (renv && rig) {
    cli::cli_abort(c(
      x = "Both {.arg renv} and {.arg rig} are {.code TRUE}",
      i = "Only one of these package management systems can be used in a given project"
    ))
  }
  if (rig && system2("which", "rig") != 0) {
    cli::cli_abort(c(
      x = "{.strong rig} not found on the system path",
      i = "See {.url https://rig.r-lib.org/} for installation instructions",
      i = "Or use {.strong renv} (set {.code renv = TRUE, rig = FALSE}) for package management in this project"
    ))
  }
  path <- usethis::create_project(path, rstudio = rstudio, open = FALSE)
  usethis::local_project(path)
  use_project_directory(
    git = git,
    raw_data_in_git = raw_data_in_git,
    renv = renv,
    packages = packages
  )
  if (renv) {
    targets::tar_renv()
    cli_alert_success("Initialising {.strong renv} in new project")
    utils::capture.output(renv::init(settings = list(snapshot.type = "implicit")))
    cat(
      "\nwith(",
      "  list(profile = Sys.getenv(\"R_PROFILE_USER\", unset = \"~/.Rprofile\")),",
      "  if (file.exists(profile)) {",
      "    sys.source(profile, envir = globalenv())",
      "  }",
      ")",
      sep = "\n",
      file = ".Rprofile",
      append = TRUE
    )
    cli_alert_success("{.strong renv} initialised")
  } else if (rig) {
    cli_alert_success("Initialising {.strong rig} in new project")
    rig_init <- processx::run("rig", c("proj", "init"), error_on_status = FALSE)
    if (rig_init$status != 0) {
      cli_alert_warning("Could not initialise rig project")
    } else {
      pkg_list <- unique(c(
        "targets", "tarchetypes", "rosswilson-nz/pipelinetools", "systemfonts",
        "tinyplot", "qualpalr", packages
      ))
      rig_packages <- processx::run("rig", c("proj", "add", pkg_list), error_on_status = FALSE)
      if (rig_packages$status != 0) {
        cli_alert_warning("Error installing project packages with rig")
      }
    }
  }
  if (git) {
    use_git()
    if (github && usethis::ui_yeah("Is it ok to push this repository to GitHub?")) {
      usethis::use_github(private = private, organisation = organisation)
    }
  } else {
    github <- FALSE
  }
  data <- list(name = fs::path_file(path), github = github)
  if (github) {
    data <- append(data, gh::gh_tree_remote(path))
    data <- append(
      data,
      list(
        url = gh::gh(
          "GET /repos/:owner/:repo",
          owner = gh::gh_tree_remote()$username,
          repo = gh::gh_tree_remote()$repo
        )$html_url
      )
    )
  }
  use_cmor_readme(data)
  cli_alert_success("DONE!")
  cli_rule()
  cli_bullets(c(
    "In the new project:",
    "*" = "Edit {.file README.Rmd} to provide an introduction to the project",
    "*" = if (github) {
      "Render {.file README.Rmd} to {.file README.md} for GitHub"
    },
    "*" = paste(
      "Use {.file _targets.R}, {.file _plan.R}, and",
      "{.file _config.R} to specify the analysis workflow"
    ),
    "i" = paste(
      "See {.url https://books.ropensci.org/targets/} for more",
      "information on the {.pkg targets} package."
    )
  ))
  cli_rule()

  if (open && usethis::ui_yeah("Open the new project now?")) {
    usethis::proj_activate(path)
  }
}

project_required_packages <- function() {
  c(
    "shiny",
    "bslib",
    "rollama",
    "httr2",
    "jsonlite",
    "dplyr",
    "purrr",
    "stringr",
    "tibble",
    "readr",
    "fs",
    "cli",
    "testthat"
  )
}

missing_project_packages <- function(packages = project_required_packages()) {
  packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
}

assert_project_packages_installed <- function(action = "run this script") {
  missing <- missing_project_packages()
  if (length(missing) == 0) {
    return(invisible(TRUE))
  }

  stop(
    paste0(
      "Missing required R packages: ",
      paste(missing, collapse = ", "),
      "\n",
      "Run `Rscript scripts/setup.R` first. ",
      "If setup was interrupted, rerun it to finish installing the project packages."
    ),
    call. = FALSE
  )
}

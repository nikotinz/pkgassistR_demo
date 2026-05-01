script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
project_root <- normalizePath(file.path(dirname(script_path), ".."), winslash = "/", mustWork = FALSE)
setwd(project_root)

source("R/load_project.R")
source_project_r()
assert_project_packages_installed("run the Shiny app")

shiny::runApp("app.R", launch.browser = FALSE)

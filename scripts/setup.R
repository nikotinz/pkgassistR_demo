script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
project_root <- normalizePath(file.path(dirname(script_path), ".."), winslash = "/", mustWork = FALSE)
setwd(project_root)

source("R/load_project.R")
source_project_r()

required_packages <- project_required_packages()

if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak", repos = "https://cran.r-project.org")
}

if (requireNamespace("pak", quietly = TRUE)) {
  pak::pak(required_packages)
} else {
  install.packages(required_packages, repos = "https://cran.r-project.org")
}

dir.create("data/index", recursive = TRUE, showWarnings = FALSE)
dir.create("data/source", recursive = TRUE, showWarnings = FALSE)

message("Setup complete. Next run `Rscript scripts/build_index.R`.")

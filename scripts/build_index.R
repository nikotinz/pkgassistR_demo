script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
project_root <- normalizePath(file.path(dirname(script_path), ".."), winslash = "/", mustWork = FALSE)
setwd(project_root)

source("R/load_project.R")
source_project_r()
assert_project_packages_installed("build the local MAMS index")

config <- rag_config()
index <- build_mams_index_from_cran(config)

message("Index created at: ", index_file_path(config))
message("Indexed package version: ", index$metadata$package_version %||% "unknown")
message("Embedding model used: ", index$metadata$embedding_model %||% "unknown")

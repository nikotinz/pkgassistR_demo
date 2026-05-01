script_path <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
project_root <- normalizePath(dirname(script_path), winslash = "/", mustWork = FALSE)
setwd(project_root)

testthat::test_dir("tests/testthat", reporter = "summary")

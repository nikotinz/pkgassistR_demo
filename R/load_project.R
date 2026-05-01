find_project_root <- function(start = getwd()) {
  current <- normalizePath(start, winslash = "/", mustWork = FALSE)

  repeat {
    if (
      file.exists(file.path(current, "app.R")) &&
      dir.exists(file.path(current, "R"))
    ) {
      return(current)
    }

    parent <- dirname(current)
    if (identical(parent, current)) {
      stop("Could not locate the project root from: ", start, call. = FALSE)
    }
    current <- parent
  }
}

source_project_r <- function(root = find_project_root(), envir = globalenv()) {
  root <- find_project_root(root)
  r_dir <- file.path(root, "R")
  files <- sort(list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE))
  files <- files[basename(files) != "load_project.R"]

  for (path in files) {
    source(path, local = envir, chdir = FALSE)
  }

  invisible(files)
}


resolve_current_cran_version <- function(package, repo = "https://cran.r-project.org") {
  available <- utils::available.packages(contriburl = contrib.url(repo, "source"))
  if (!package %in% rownames(available)) {
    stop("Package not found in CRAN source index: ", package, call. = FALSE)
  }

  available[package, "Version"]
}

build_cran_source_url <- function(package = "MAMS", version = NULL, repo = "https://cran.r-project.org") {
  version <- trimws(version %||% "")
  current_version <- tryCatch(resolve_current_cran_version(package, repo), error = function(...) NA_character_)

  if (!nzchar(version)) {
    version <- current_version
    path <- sprintf("%s/src/contrib/%s_%s.tar.gz", repo, package, version)
  } else if (!is.na(current_version) && identical(version, current_version)) {
    path <- sprintf("%s/src/contrib/%s_%s.tar.gz", repo, package, version)
  } else {
    path <- sprintf("%s/src/contrib/Archive/%s/%s_%s.tar.gz", repo, package, package, version)
  }

  list(url = path, version = version)
}

download_cran_source_package <- function(package = "MAMS", version = NULL, dest_dir = tempdir(), repo = "https://cran.r-project.org") {
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  target <- build_cran_source_url(package = package, version = version, repo = repo)
  dest <- file.path(dest_dir, basename(target$url))
  utils::download.file(target$url, destfile = dest, mode = "wb", quiet = FALSE)

  list(path = dest, version = target$version, url = target$url)
}

unpack_source_package <- function(tarball, dest_dir = tempdir()) {
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  utils::untar(tarball, exdir = dest_dir)

  package_name <- sub("_.*$", "", basename(tarball))
  package_dir <- file.path(dest_dir, package_name)
  if (!dir.exists(package_dir)) {
    stop("Expected unpacked package directory was not created: ", package_dir, call. = FALSE)
  }

  package_dir
}

extract_package_version <- function(package_dir) {
  desc_path <- file.path(package_dir, "DESCRIPTION")
  if (!file.exists(desc_path)) {
    return(NA_character_)
  }

  desc <- read.dcf(desc_path)
  desc[1, "Version"]
}

make_corpus_rows <- function(source_type, source_file, topic, texts, function_name = NA_character_, package_version = NA_character_) {
  texts <- texts[nzchar(trimws(texts))]
  if (length(texts) == 0) {
    return(tibble::tibble())
  }

  doc_id <- paste(source_type, topic, sep = "::")
  tibble::tibble(
    doc_id = doc_id,
    source_type = source_type,
    source_file = source_file,
    topic = topic,
    chunk_id = paste(doc_id, sprintf("chunk-%03d", seq_along(texts)), sep = "::"),
    chunk_text = unname(texts),
    function_name = function_name %||% NA_character_,
    package_version = package_version
  )
}

extract_readme_corpus <- function(package_dir, package_version) {
  files <- list.files(package_dir, pattern = "^README(\\.[A-Za-z0-9]+)?$", full.names = TRUE, ignore.case = TRUE)
  if (length(files) == 0) {
    return(tibble::tibble())
  }

  dplyr::bind_rows(lapply(files, function(path) {
    sections <- split_markdown_sections(safe_read_text(path))
    texts <- unlist(lapply(sections, function(section) {
      section_chunks <- paragraph_chunks(section$text)
      paste(section$title, section_chunks, sep = "\n\n")
    }), use.names = FALSE)

    make_corpus_rows(
      source_type = "readme",
      source_file = fs::path_rel(path, package_dir),
      topic = tools::file_path_sans_ext(basename(path)),
      texts = texts,
      package_version = package_version
    )
  }))
}

extract_vignette_corpus <- function(package_dir, package_version) {
  vignette_dir <- file.path(package_dir, "vignettes")
  if (!dir.exists(vignette_dir)) {
    return(tibble::tibble())
  }

  files <- list.files(vignette_dir, pattern = "\\.(Rmd|qmd|md|Rnw)$", full.names = TRUE, ignore.case = TRUE)
  if (length(files) == 0) {
    return(tibble::tibble())
  }

  dplyr::bind_rows(lapply(files, function(path) {
    sections <- split_markdown_sections(safe_read_text(path))
    texts <- unlist(lapply(sections, function(section) {
      section_chunks <- paragraph_chunks(section$text)
      paste(section$title, section_chunks, sep = "\n\n")
    }), use.names = FALSE)

    make_corpus_rows(
      source_type = "vignette",
      source_file = fs::path_rel(path, package_dir),
      topic = tools::file_path_sans_ext(basename(path)),
      texts = texts,
      package_version = package_version
    )
  }))
}

rd_to_text <- function(path) {
  rd <- tools::parse_Rd(path)
  tmp <- tempfile(fileext = ".txt")
  on.exit(unlink(tmp), add = TRUE)
  tools::Rd2txt(rd, out = tmp, options = list(width = 80))
  safe_read_text(tmp)
}

extract_rd_corpus <- function(package_dir, package_version) {
  man_dir <- file.path(package_dir, "man")
  if (!dir.exists(man_dir)) {
    return(tibble::tibble())
  }

  files <- list.files(man_dir, pattern = "\\.Rd$", full.names = TRUE)
  if (length(files) == 0) {
    return(tibble::tibble())
  }

  dplyr::bind_rows(lapply(files, function(path) {
    topic <- tools::file_path_sans_ext(basename(path))
    rendered <- rd_to_text(path)
    chunks <- paragraph_chunks(rendered)

    make_corpus_rows(
      source_type = "rd",
      source_file = fs::path_rel(path, package_dir),
      topic = topic,
      texts = chunks,
      function_name = topic,
      package_version = package_version
    )
  }))
}

extract_source_corpus <- function(package_dir, package_version) {
  source_dir <- file.path(package_dir, "R")
  if (!dir.exists(source_dir)) {
    return(tibble::tibble())
  }

  files <- list.files(source_dir, pattern = "\\.R$", full.names = TRUE)
  if (length(files) == 0) {
    return(tibble::tibble())
  }

  rows <- lapply(files, function(path) {
    blocks <- split_source_functions(safe_read_text(path))
    topic <- tools::file_path_sans_ext(basename(path))

    dplyr::bind_rows(lapply(blocks, function(block) {
      texts <- paragraph_chunks(block$text, max_chars = 1400L, min_chars = 500L)
      if (length(texts) == 0) {
        texts <- block$text
      }

      make_corpus_rows(
        source_type = "source",
        source_file = fs::path_rel(path, package_dir),
        topic = topic,
        texts = texts,
        function_name = block$function_name,
        package_version = package_version
      )
    }))
  })

  dplyr::bind_rows(rows)
}

extract_package_corpus <- function(package_dir) {
  package_version <- extract_package_version(package_dir)

  corpus <- dplyr::bind_rows(
    extract_readme_corpus(package_dir, package_version),
    extract_vignette_corpus(package_dir, package_version),
    extract_rd_corpus(package_dir, package_version),
    extract_source_corpus(package_dir, package_version)
  )

  dplyr::distinct(corpus, chunk_id, .keep_all = TRUE)
}

download_and_extract_mams_corpus <- function(config = rag_config()) {
  download <- download_cran_source_package(
    package = config$package_name,
    version = config$mams_version,
    dest_dir = config$source_dir,
    repo = config$cran_repo
  )

  package_dir <- unpack_source_package(download$path, dest_dir = config$source_dir)
  corpus <- extract_package_corpus(package_dir)

  list(
    corpus = corpus,
    package_dir = package_dir,
    package_version = extract_package_version(package_dir),
    source_url = download$url,
    tarball = download$path
  )
}


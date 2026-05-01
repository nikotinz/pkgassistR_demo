testthat::test_that("package corpus extraction returns expected source types and stable ids", {
  fixture_dir <- file.path(tempdir(), "mams_fixture_pkg")
  unlink(fixture_dir, recursive = TRUE, force = TRUE)
  write_fixture_package(fixture_dir)

  corpus_a <- extract_package_corpus(fixture_dir)
  corpus_b <- extract_package_corpus(fixture_dir)

  testthat::expect_true(all(c("readme", "vignette", "rd", "source") %in% unique(corpus_a$source_type)))
  testthat::expect_true(all(c("doc_id", "source_type", "source_file", "topic", "chunk_id", "chunk_text", "function_name", "package_version") %in% names(corpus_a)))
  testthat::expect_true(any(corpus_a$function_name == "build_design", na.rm = TRUE))
  testthat::expect_identical(corpus_a$chunk_id, corpus_b$chunk_id)
  testthat::expect_true(all(nzchar(corpus_a$chunk_text)))
})


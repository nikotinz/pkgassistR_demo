testthat::test_that("startup status reports missing index gracefully", {
  config <- rag_config()
  config$index_dir <- file.path(tempdir(), "missing-index-dir")

  status <- app_startup_status(
    config = config,
    ping_fun = function(server) list(reachable = FALSE, version = NA_character_, message = "offline"),
    model_status_fun = function(model, server) FALSE
  )

  testthat::expect_false(status$index_ready)
  testthat::expect_false(status$ollama$reachable)
  testthat::expect_false(status$chat_model_installed)
  testthat::expect_false(status$embed_model_installed)
})

testthat::test_that("startup status reads existing index metadata", {
  config <- rag_config()
  config$index_dir <- file.path(tempdir(), "ready-index-dir")
  dir.create(config$index_dir, recursive = TRUE, showWarnings = FALSE)

  saveRDS(
    list(
      corpus = tibble::tibble(),
      embeddings = matrix(numeric(), nrow = 0L, ncol = 0L),
      metadata = list(package_version = "9.9.9")
    ),
    index_file_path(config)
  )

  status <- app_startup_status(
    config = config,
    ping_fun = function(server) list(reachable = TRUE, version = "0.0.0", message = "ok"),
    model_status_fun = function(model, server) TRUE
  )

  testthat::expect_true(status$index_ready)
  testthat::expect_equal(status$package_version, "9.9.9")
  testthat::expect_true(status$chat_model_installed)
  testthat::expect_true(status$embed_model_installed)
})

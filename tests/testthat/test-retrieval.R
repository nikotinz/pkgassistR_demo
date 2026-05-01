testthat::test_that("retrieval applies documentation bias without changing cosine math", {
  corpus <- tibble::tibble(
    doc_id = c("rd::build_design", "source::design"),
    source_type = c("rd", "source"),
    source_file = c("man/build_design.Rd", "R/design.R"),
    topic = c("build_design", "design"),
    chunk_id = c("rd::build_design::chunk-001", "source::design::chunk-001"),
    chunk_text = c("Build a design with arms and stages.", "Implementation details for build_design."),
    function_name = c("build_design", "build_design"),
    package_version = c("0.0.1", "0.0.1")
  )

  index <- list(
    corpus = corpus,
    embeddings = rbind(c(0.80, 0.60), c(0.80, 0.60)),
    metadata = list()
  )

  config <- rag_config()
  config$docs_bias <- 1.2

  results <- retrieve_chunks(
    query = "How do I build a design?",
    index = index,
    config = config,
    query_embedding = matrix(c(0.80, 0.60), nrow = 1)
  )

  testthat::expect_equal(round(results$raw_score[1], 6), 1)
  testthat::expect_equal(results$source_type[1], "rd")
  testthat::expect_true(results$score[1] > results$score[2])
  testthat::expect_identical(results$citation_id, c("C1", "C2"))
})

testthat::test_that("retrieval query preparation keeps original wording and adds normalized phrasing", {
  config <- rag_config()
  prepared <- prepare_retrieval_query(
    "Show me a simple MAMS usage example for a two-stage design with 5 groups",
    config = config,
    rewrite_fun = function(query, config) "mams example with K = 5 experimental treatments and J = 2 stages"
  )

  testthat::expect_match(prepared, "5 groups", fixed = TRUE)
  testthat::expect_match(prepared, "K = 5", fixed = TRUE)
  testthat::expect_match(prepared, "J = 2", fixed = TRUE)
})

testthat::test_that("heuristic expansion returns only added hints, not the original query", {
  hints <- heuristic_query_expansion(
    "Show me a simple MAMS usage example for a two-stage design with 5 arms"
  )

  testthat::expect_match(hints, "K parameter for experimental treatments or arms", fixed = TRUE)
  testthat::expect_match(hints, "two-stage design implies J = 2", fixed = TRUE)
  testthat::expect_no_match(hints, "Show me a simple MAMS usage example", fixed = TRUE)
})

testthat::test_that("retrieval query details avoid duplicating the original question in heuristic text", {
  details <- build_retrieval_query_details(
    "Show me a simple MAMS usage example for a two-stage design with 5 arms",
    config = rag_config(),
    rewrite_fun = function(query, config) "MAMS usage example for a two-stage design with K=5 treatments"
  )

  testthat::expect_identical(
    details$heuristic,
    "K parameter for experimental treatments or arms J parameter for number of stages two-stage design implies J = 2 5 arms implies K = 5"
  )
  testthat::expect_equal(
    lengths(regmatches(details$combined, gregexpr("Show me a simple MAMS usage example for a two-stage design with 5 arms", details$combined, fixed = TRUE))),
    1L
  )
})

testthat::test_that("retrieval boosts MAMS parameter documentation for groups and stages questions", {
  corpus <- tibble::tibble(
    doc_id = c("rd::mams", "rd::other"),
    source_type = c("rd", "rd"),
    source_file = c("man/mams.Rd", "man/other.Rd"),
    topic = c("mams", "other"),
    chunk_id = c("rd::mams::chunk-001", "rd::other::chunk-001"),
    chunk_text = c(
      "K Number of experimental treatments. J Number of stages. The mams function defines a design.",
      "General package notes without parameter definitions."
    ),
    function_name = c("mams", "other"),
    package_version = c("0.0.1", "0.0.1")
  )

  index <- list(
    corpus = corpus,
    embeddings = rbind(c(0.5, 0.5), c(0.5, 0.5)),
    metadata = list()
  )

  results <- retrieve_chunks(
    query = "Show me a simple MAMS usage example for a two-stage design with 5 groups",
    index = index,
    config = rag_config(),
    query_embedding = matrix(c(0.5, 0.5), nrow = 1)
  )

  testthat::expect_equal(results$topic[1], "mams")
  testthat::expect_true(results$parameter_score[1] > results$parameter_score[2])
  testthat::expect_true(results$lexical_score[1] >= results$lexical_score[2])
})

testthat::test_that("query rewrite falls back quietly when rewriting is unavailable", {
  config <- rag_config()
  config$query_rewrite_enabled <- TRUE

  rewritten <- rewrite_query_with_llm(
    "two-stage design with 5 groups",
    config = config,
    ping_fun = function(server) list(reachable = FALSE),
    model_status_fun = function(model, server) TRUE,
    query_fun = function(prompt, model, server) "unused"
  )

  testthat::expect_identical(rewritten, "")
})

testthat::test_that("query rewrite uses the local model output when available", {
  config <- rag_config()
  config$query_rewrite_enabled <- TRUE
  config$ollama_rewrite_model <- "gemma4:e2b"

  rewritten <- rewrite_query_with_llm(
    "two-stage design with 5 groups",
    config = config,
    ping_fun = function(server) list(reachable = TRUE),
    model_status_fun = function(model, server) TRUE,
    query_fun = function(prompt, model, server) "Rewritten query: mams K experimental treatments 5 J 2 stages"
  )

  testthat::expect_match(rewritten, "K experimental treatments 5", fixed = TRUE)
  testthat::expect_match(rewritten, "J 2 stages", fixed = TRUE)
})

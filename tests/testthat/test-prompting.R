testthat::test_that("prompt assembly includes context and code instructions", {
  retrieved <- tibble::tibble(
    citation_id = c("C1", "C2"),
    source_type = c("rd", "source"),
    topic = c("build_design", "design"),
    function_name = c("build_design", "summarize_design"),
    source_file = c("man/build_design.Rd", "R/design.R"),
    chunk_text = c("Build a design with arms and stages.", "Summarize the design object.")
  )

  prompt <- build_answer_prompt("Show me example code for a design.", retrieved)

  testthat::expect_match(prompt, "ANSWER:")
  testthat::expect_match(prompt, "CODE:")
  testthat::expect_match(prompt, "\\[C1\\]")
  testthat::expect_match(prompt, "build_design")
})

testthat::test_that("prompt assembly includes synthesis hints for MAMS parameter mapping", {
  retrieved <- tibble::tibble(
    citation_id = "C1",
    source_type = "rd",
    topic = "mams",
    function_name = "mams",
    source_file = "man/mams.Rd",
    chunk_text = "K Number of experimental treatments. J Number of stages."
  )

  prompt <- build_answer_prompt(
    "Show me a simple MAMS usage example for a two-stage design with 5 groups",
    retrieved
  )

  testthat::expect_match(prompt, "synthesize a simple example", fixed = TRUE)
  testthat::expect_match(prompt, "K", fixed = TRUE)
  testthat::expect_match(prompt, "J = 2", fixed = TRUE)
  testthat::expect_match(prompt, "5 groups", fixed = TRUE)
})

testthat::test_that("low evidence note is added and citations are preserved", {
  retrieved <- tibble::tibble(
    citation_id = c("C1", "C2"),
    source_type = c("rd", "source"),
    topic = c("build_design", "design"),
    function_name = c("build_design", "summarize_design"),
    source_file = c("man/build_design.Rd", "R/design.R"),
    chunk_text = c("Build a design with arms and stages.", "Summarize the design object."),
    raw_score = c(0.12, 0.11),
    score = c(0.14, 0.11)
  )

  parsed <- parse_model_response("ANSWER:\nUse build_design for setup [C1].\n\nCODE:\nbuild_design(arms = 3, stages = 2)\n\nFUNCTIONS:\nbuild_design")
  guarded <- apply_low_evidence_guard(parsed$answer, evidence = 0.12, threshold = 0.22)
  cited <- extract_cited_chunks(guarded, retrieved)

  testthat::expect_match(guarded, "Evidence is weak")
  testthat::expect_equal(nrow(cited), 1)
  testthat::expect_equal(cited$citation_id[[1]], "C1")
})

testthat::test_that("question parsing extracts requested groups and stages", {
  values <- extract_requested_design_values(
    "Show me a simple MAMS usage example for a two-stage design with 5 groups"
  )

  testthat::expect_equal(values$groups, 5L)
  testthat::expect_equal(values$stages, 2L)
})

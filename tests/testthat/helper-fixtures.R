write_fixture_package <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(path, "man"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(path, "R"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(path, "vignettes"), recursive = TRUE, showWarnings = FALSE)

  writeLines(
    c(
      "Package: MAMS",
      "Version: 0.0.1",
      "Title: Test Fixture",
      "Description: Fixture package for local corpus tests."
    ),
    file.path(path, "DESCRIPTION")
  )

  writeLines(
    c(
      "# MAMS Fixture",
      "",
      "This package demonstrates a simple design workflow.",
      "",
      "## Usage",
      "",
      "Use build_design to define the design and summarize_design to inspect it."
    ),
    file.path(path, "README.md")
  )

  writeLines(
    c(
      "---",
      "title: Getting Started",
      "---",
      "",
      "# Overview",
      "",
      "The vignette explains how to build a simple multi-arm design.",
      "",
      "## Example",
      "",
      "Call build_design and then summarize_design."
    ),
    file.path(path, "vignettes", "getting-started.Rmd")
  )

  writeLines(
    c(
      "\\name{build_design}",
      "\\alias{build_design}",
      "\\title{Build a design}",
      "\\description{Create a simple multi-arm multi-stage design.}",
      "\\usage{build_design(arms, stages)}",
      "\\arguments{",
      "  \\item{arms}{Number of treatment arms.}",
      "  \\item{stages}{Number of stages.}",
      "}",
      "\\value{A list describing the design.}",
      "\\examples{build_design(arms = 3, stages = 2)}"
    ),
    file.path(path, "man", "build_design.Rd")
  )

  writeLines(
    c(
      "build_design <- function(arms, stages) {",
      "  structure(list(arms = arms, stages = stages), class = 'mams_design')",
      "}",
      "",
      "summarize_design <- function(design) {",
      "  sprintf('Design with %s arms and %s stages', design$arms, design$stages)",
      "}"
    ),
    file.path(path, "R", "design.R")
  )

  invisible(path)
}


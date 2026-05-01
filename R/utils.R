`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || (is.character(x) && !nzchar(x[1]))) {
    return(y)
  }

  x
}

normalize_text <- function(text) {
  text <- enc2utf8(text %||% "")
  text <- gsub("\r\n?", "\n", text)
  text <- gsub("[ \t]+", " ", text)
  text <- gsub("\n{3,}", "\n\n", text)
  trimws(text)
}

safe_read_text <- function(path) {
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

paragraph_chunks <- function(text, max_chars = 1200L, min_chars = 250L) {
  text <- normalize_text(text)
  if (!nzchar(text)) {
    return(character())
  }

  paragraphs <- unlist(strsplit(text, "\n\\s*\n", perl = TRUE), use.names = FALSE)
  paragraphs <- trimws(paragraphs)
  paragraphs <- paragraphs[nzchar(paragraphs)]

  if (length(paragraphs) == 0) {
    return(character())
  }

  chunks <- character()
  current <- character()
  current_len <- 0L

  flush_chunk <- function() {
    if (length(current) == 0) {
      return(invisible(NULL))
    }

    chunk <<- paste(current, collapse = "\n\n")
    chunks <<- c(chunks, normalize_text(chunk))
    current <<- character()
    current_len <<- 0L
    invisible(NULL)
  }

  for (paragraph in paragraphs) {
    para_len <- nchar(paragraph, type = "chars")

    if (current_len > 0L && (current_len + para_len + 2L) > max_chars) {
      flush_chunk()
    }

    if (para_len > max_chars) {
      words <- strsplit(paragraph, "\\s+", perl = TRUE)[[1]]
      part <- character()
      part_len <- 0L

      for (word in words) {
        word_len <- nchar(word, type = "chars")
        if (part_len > 0L && (part_len + word_len + 1L) > max_chars) {
          chunks <- c(chunks, paste(part, collapse = " "))
          part <- character()
          part_len <- 0L
        }

        part <- c(part, word)
        part_len <- part_len + word_len + 1L
      }

      if (length(part) > 0L) {
        chunks <- c(chunks, paste(part, collapse = " "))
      }
      next
    }

    current <- c(current, paragraph)
    current_len <- current_len + para_len + 2L

    if (current_len >= min_chars) {
      flush_chunk()
    }
  }

  flush_chunk()
  chunks[nzchar(chunks)]
}

split_markdown_sections <- function(text) {
  text <- normalize_text(text)
  lines <- unlist(strsplit(text, "\n", fixed = TRUE), use.names = FALSE)
  if (length(lines) == 0) {
    return(list())
  }

  sections <- list()
  title <- "Overview"
  buffer <- character()

  flush_section <- function() {
    content <- normalize_text(paste(buffer, collapse = "\n"))
    if (nzchar(content)) {
      sections[[length(sections) + 1L]] <<- list(title = title, text = content)
    }
    invisible(NULL)
  }

  for (line in lines) {
    if (grepl("^#{1,6}\\s+", line)) {
      flush_section()
      title <- trimws(sub("^#{1,6}\\s+", "", line))
      buffer <- character()
      next
    }

    buffer <- c(buffer, line)
  }

  flush_section()
  sections
}

split_source_functions <- function(text) {
  lines <- unlist(strsplit(text, "\n", fixed = TRUE), use.names = FALSE)
  if (length(lines) == 0) {
    return(list())
  }

  starts <- grep("^([A-Za-z][A-Za-z0-9._]*)\\s*(<-|=)\\s*function\\s*\\(", lines, perl = TRUE)

  if (length(starts) == 0) {
    return(list(list(function_name = NA_character_, text = normalize_text(text))))
  }

  starts <- c(starts, length(lines) + 1L)
  blocks <- vector("list", length(starts) - 1L)

  for (i in seq_len(length(starts) - 1L)) {
    from <- starts[i]
    to <- starts[i + 1L] - 1L
    header <- lines[from]
    function_name <- sub("^([A-Za-z][A-Za-z0-9._]*)\\s*(<-|=)\\s*function\\s*\\(.*$", "\\1", header, perl = TRUE)
    blocks[[i]] <- list(
      function_name = function_name,
      text = normalize_text(paste(lines[from:to], collapse = "\n"))
    )
  }

  blocks
}

render_text_block <- function(text) {
  paragraphs <- unlist(strsplit(normalize_text(text), "\n\\s*\n", perl = TRUE), use.names = FALSE)
  paragraphs <- paragraphs[nzchar(trimws(paragraphs))]

  if (length(paragraphs) == 0) {
    return(shiny::tags$p("No answer was produced."))
  }

  shiny::tagList(lapply(paragraphs, function(paragraph) shiny::tags$p(paragraph)))
}

status_badge <- function(label, value) {
  shiny::tags$div(
    class = "status-badge",
    shiny::tags$span(class = "status-label", label),
    shiny::tags$span(class = "status-value", value)
  )
}

format_evidence <- function(value) {
  if (is.null(value) || is.na(value)) {
    return("n/a")
  }

  sprintf("%.3f", value)
}

explain_evidence_score <- function(value) {
  if (is.null(value) || is.na(value)) {
    return("No evidence score is available yet.")
  }

  paste(
    sprintf("Evidence score: %.3f.", value),
    "This is the strongest raw semantic similarity between your question and the retrieved MAMS chunks before extra ranking boosts are applied.",
    "Higher usually means the retrieved evidence matches the question more directly, but it is a retrieval signal, not a confidence guarantee."
  )
}

noop_logger <- function(message, progress = NULL) {
  invisible(NULL)
}

call_logger <- function(log_fun = NULL, message, progress = NULL) {
  log_fun <- log_fun %||% noop_logger
  log_fun(message = message, progress = progress)
  invisible(NULL)
}

format_trace_entry <- function(message, timestamp = Sys.time()) {
  sprintf("[%s] %s", format(timestamp, "%H:%M:%S"), message)
}

truncate_preview <- function(text, max_chars = 1200L) {
  text <- normalize_text(paste(text, collapse = "\n"))
  max_chars <- as.integer(max_chars %||% 1200L)

  if (!nzchar(text) || is.na(max_chars) || max_chars <= 0L) {
    return("")
  }

  if (nchar(text, type = "chars") <= max_chars) {
    return(text)
  }

  paste0(substr(text, 1L, max_chars), " ...<truncated>")
}

llm_trace_file_path <- function(config = rag_config()) {
  file.path(config$llm_trace_dir, "llm_trace.jsonl")
}

write_llm_trace <- function(
  event_type,
  model,
  server,
  context,
  request_text = "",
  response_text = "",
  elapsed_ms = NA_real_,
  metadata = list(),
  config = rag_config()
) {
  if (!isTRUE(config$llm_trace_enabled)) {
    return(invisible(NULL))
  }

  dir.create(config$llm_trace_dir, recursive = TRUE, showWarnings = FALSE)

  payload <- list(
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3%z"),
    event_type = event_type,
    model = model,
    server = server,
    context = context,
    elapsed_ms = if (is.na(elapsed_ms)) NULL else round(as.numeric(elapsed_ms), 1),
    request_preview = truncate_preview(request_text, config$llm_trace_max_chars),
    response_preview = truncate_preview(response_text, config$llm_trace_max_chars),
    metadata = metadata
  )

  line <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")
  cat(line, "\n", file = llm_trace_file_path(config), append = TRUE)
  invisible(NULL)
}

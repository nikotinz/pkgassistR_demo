ollama_ping <- function(server) {
  if (!requireNamespace("rollama", quietly = TRUE)) {
    return(list(reachable = FALSE, version = NA_character_, message = "The `rollama` package is not installed."))
  }

  reachable <- tryCatch(
    isTRUE(rollama::ping_ollama(server = server, silent = TRUE)),
    error = function(...) FALSE
  )

  version <- tryCatch(
    as.character(rollama::ping_ollama(server = server, silent = TRUE, version = TRUE)),
    error = function(...) NA_character_
  )

  list(
    reachable = reachable,
    version = version,
    message = if (reachable) "Ollama reachable." else "Ollama not reachable."
  )
}

ollama_model_installed <- function(model, server) {
  if (!requireNamespace("rollama", quietly = TRUE)) {
    return(FALSE)
  }

  tryCatch(
    isTRUE(rollama::check_model_installed(model = model, server = server)),
    error = function(...) FALSE
  )
}

embed_texts <- function(text, model, server, log_fun = NULL, context = "embedding request") {
  if (!requireNamespace("rollama", quietly = TRUE)) {
    stop("The `rollama` package is required to create embeddings.", call. = FALSE)
  }

  config <- rag_config()
  start_time <- Sys.time()
  call_logger(
    log_fun,
    sprintf("Calling embedding model `%s` for %s.", model, context)
  )

  embeddings <- rollama::embed_text(
    text = text,
    model = model,
    server = server
  )

  matrix <- as.matrix(embeddings)
  storage.mode(matrix) <- "double"
  elapsed_ms <- as.numeric(difftime(Sys.time(), start_time, units = "secs")) * 1000
  write_llm_trace(
    event_type = "embedding",
    model = model,
    server = server,
    context = context,
    request_text = text,
    response_text = sprintf("Embedding matrix with %s row(s) and %s column(s).", nrow(matrix), ncol(matrix)),
    elapsed_ms = elapsed_ms,
    metadata = list(
      input_count = if (length(text) == 1L) 1L else length(text),
      embedding_rows = nrow(matrix),
      embedding_cols = ncol(matrix)
    ),
    config = config
  )
  call_logger(
    log_fun,
    sprintf("Embedding response received from `%s` in %.0f ms.", model, elapsed_ms)
  )
  matrix
}

query_model <- function(prompt, model, server, log_fun = NULL, context = "chat request") {
  if (!requireNamespace("rollama", quietly = TRUE)) {
    stop("The `rollama` package is required to query the local model.", call. = FALSE)
  }

  config <- rag_config()
  start_time <- Sys.time()
  call_logger(
    log_fun,
    sprintf("Sending %s to chat model `%s`.", context, model)
  )

  response <- rollama::query(
    q = prompt,
    model = model,
    server = server,
    stream = FALSE,
    output = "text",
    verbose = FALSE,
    model_params = list(
      temperature = 0,
      seed = 42
    )
  )

  elapsed_ms <- as.numeric(difftime(Sys.time(), start_time, units = "secs")) * 1000
  write_llm_trace(
    event_type = "chat",
    model = model,
    server = server,
    context = context,
    request_text = prompt,
    response_text = response,
    elapsed_ms = elapsed_ms,
    metadata = list(
      prompt_chars = nchar(prompt, type = "chars"),
      response_chars = nchar(response, type = "chars")
    ),
    config = config
  )
  call_logger(
    log_fun,
    sprintf("Chat response received from `%s` in %.0f ms.", model, elapsed_ms)
  )

  response
}

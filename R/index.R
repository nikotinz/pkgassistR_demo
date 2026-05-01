empty_index <- function() {
  list(
    corpus = tibble::tibble(),
    embeddings = matrix(numeric(), nrow = 0L, ncol = 0L),
    metadata = list()
  )
}

save_index <- function(index, config = rag_config()) {
  dir.create(config$index_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(index, index_file_path(config))
  invisible(index_file_path(config))
}

load_index <- function(config = rag_config()) {
  readRDS(index_file_path(config))
}

load_index_if_available <- function(config = rag_config()) {
  path <- index_file_path(config)
  if (!file.exists(path)) {
    return(NULL)
  }

  load_index(config)
}

build_embedding_index <- function(corpus, config = rag_config()) {
  if (nrow(corpus) == 0) {
    stop("Corpus is empty. Nothing to index.", call. = FALSE)
  }

  models <- c(config$ollama_embed_model, config$ollama_embed_fallback_model)
  models <- unique(models[nzchar(models)])
  last_error <- NULL

  for (model in models) {
    attempt <- tryCatch(
      embed_texts(corpus$chunk_text, model = model, server = config$ollama_base_url),
      error = function(e) {
        last_error <<- e
        NULL
      }
    )

    if (!is.null(attempt)) {
      return(list(
        corpus = corpus,
        embeddings = attempt,
        metadata = list(
          package_name = config$package_name,
          package_version = unique(corpus$package_version)[1] %||% NA_character_,
          built_at = as.character(Sys.time()),
          embedding_model = model
        )
      ))
    }
  }

  model_list <- paste(models, collapse = ", ")
  help_text <- paste(
    "Failed to build embeddings with the configured models.",
    sprintf("Tried: %s.", model_list),
    sprintf("Last error: %s", conditionMessage(last_error)),
    "",
    "This step requires an embedding model in Ollama.",
    "A chat model such as `gemma4:e2b` can answer questions later, but it cannot build the retrieval index.",
    "",
    "Recommended fix:",
    sprintf("  ollama pull %s", config$ollama_embed_model),
    sprintf("Optional fallback: ollama pull %s", config$ollama_embed_fallback_model),
    "",
    "If you want to keep `gemma4:e2b` for answering questions, set it as `OLLAMA_CHAT_MODEL` in `.Renviron` after the index is built.",
    sep = "\n"
  )

  stop(help_text, call. = FALSE)
}

cosine_similarity <- function(matrix, vector) {
  numerator <- drop(matrix %*% vector)
  matrix_norm <- sqrt(rowSums(matrix * matrix))
  vector_norm <- sqrt(sum(vector * vector))
  denominator <- pmax(matrix_norm * vector_norm, .Machine$double.eps)
  numerator / denominator
}

docs_bias_multiplier <- function(source_type, docs_bias = 1.15) {
  ifelse(source_type %in% c("readme", "vignette", "rd"), docs_bias, 1)
}

heuristic_query_expansion <- function(query) {
  lower <- tolower(normalize_text(query))
  hints <- character()

  if (grepl("\\bgroup(s)?\\b|\\barm(s)?\\b|\\btreatment(s)?\\b", lower)) {
    hints <- c(hints, "K parameter for experimental treatments or arms")
  }

  if (grepl("\\bstage(s)?\\b|\\binterim\\b", lower)) {
    hints <- c(hints, "J parameter for number of stages")
  }

  if (grepl("\\btwo[ -]?stage\\b|\\b2[ -]?stage\\b|\\b2 stages\\b", lower)) {
    hints <- c(hints, "two-stage design implies J = 2")
  }

  if (grepl("\\bthree[ -]?stage\\b|\\b3[ -]?stage\\b|\\b3 stages\\b", lower)) {
    hints <- c(hints, "three-stage design implies J = 3")
  }

  if (grepl("\\bfive groups\\b|\\b5 groups\\b|\\bfive arms\\b|\\b5 arms\\b", lower)) {
    hints <- c(hints, "5 arms implies K = 5")
  }

  unique(hints) |> paste(collapse = " ")
}

sanitize_rewritten_query <- function(text) {
  text <- normalize_text(text)
  if (!nzchar(text)) {
    return("")
  }

  text <- sub("^(rewritten query|normalized query|query)\\s*:\\s*", "", text, ignore.case = TRUE)
  text <- unlist(strsplit(text, "\n", fixed = TRUE), use.names = FALSE)[1]
  text <- gsub("[`\"]", "", text)
  trimws(text)
}

build_query_rewrite_prompt <- function(query) {
  paste(
    "Rewrite the user question for retrieval over the R package MAMS.",
    "Do not answer the question.",
    "Keep the original meaning.",
    "Translate informal wording into package terminology when helpful.",
    "Prefer explicit parameter language such as K for experimental treatments and J for stages when the request implies them.",
    "Add likely function or topic terms only if they are strongly suggested by the request.",
    "Return exactly one line with the rewritten retrieval query and nothing else.",
    "",
    sprintf("User question: %s", normalize_text(query)),
    sep = "\n"
  )
}

rewrite_query_with_llm <- function(
  query,
  config = rag_config(),
  ping_fun = ollama_ping,
  model_status_fun = ollama_model_installed,
  query_fun = query_model,
  log_fun = NULL
) {
  original <- normalize_text(query)

  if (!isTRUE(config$query_rewrite_enabled)) {
    call_logger(log_fun, "Query rewrite disabled; using the original wording.")
    return("")
  }

  ping <- tryCatch(ping_fun(config$ollama_base_url), error = function(...) list(reachable = FALSE))
  if (!isTRUE(ping$reachable)) {
    call_logger(log_fun, "Ollama rewrite check failed; skipping query rewrite.")
    return("")
  }

  rewrite_model <- config$ollama_rewrite_model %||% config$ollama_chat_model
  if (!isTRUE(model_status_fun(rewrite_model, config$ollama_base_url))) {
    call_logger(log_fun, sprintf("Rewrite model `%s` is not installed; skipping query rewrite.", rewrite_model))
    return("")
  }

  call_logger(log_fun, sprintf("Rewriting the question with `%s` for retrieval.", rewrite_model))
  rewritten <- tryCatch(
    query_fun(
      prompt = build_query_rewrite_prompt(original),
      model = rewrite_model,
      server = config$ollama_base_url,
      log_fun = log_fun,
      context = "query rewrite"
    ),
    error = function(...) ""
  )

  rewritten <- sanitize_rewritten_query(rewritten)
  if (!nzchar(rewritten) || identical(tolower(rewritten), tolower(original))) {
    call_logger(log_fun, "Rewrite did not add anything useful; keeping the original question for retrieval.")
    return("")
  }

  call_logger(log_fun, "Query rewrite produced a domain-specific retrieval phrasing.")
  rewritten
}

build_retrieval_query_details <- function(
  query,
  config = rag_config(),
  rewrite_fun = rewrite_query_with_llm,
  log_fun = NULL
) {
  original <- normalize_text(query)
  call_logger(log_fun, "Preparing retrieval query details.")
  rewritten <- rewrite_fun(original, config = config, log_fun = log_fun)
  heuristic <- heuristic_query_expansion(original)
  if (nzchar(heuristic)) {
    call_logger(log_fun, "Added heuristic retrieval hints from MAMS-specific rules.")
  }

  parts <- unique(c(original, rewritten, heuristic))
  parts <- parts[nzchar(parts)]
  list(
    original = original,
    rewritten = rewritten,
    heuristic = heuristic,
    combined = paste(parts, collapse = " ")
  )
}

prepare_retrieval_query <- function(
  query,
  config = rag_config(),
  rewrite_fun = rewrite_query_with_llm,
  log_fun = NULL
) {
  build_retrieval_query_details(
    query = query,
    config = config,
    rewrite_fun = rewrite_fun,
    log_fun = log_fun
  )$combined
}

query_keywords <- function(query) {
  tokens <- unlist(strsplit(tolower(normalize_text(query)), "[^a-z0-9]+", perl = TRUE), use.names = FALSE)
  tokens <- tokens[nzchar(tokens)]
  tokens <- unique(tokens)
  stopwords <- c(
    "a", "an", "and", "for", "from", "how", "i", "in", "is", "me", "of", "on",
    "or", "show", "simple", "the", "to", "usage", "use", "with", "what"
  )
  tokens[!tokens %in% stopwords]
}

lexical_overlap_score <- function(query, corpus) {
  keywords <- query_keywords(query)
  if (length(keywords) == 0) {
    return(rep(0, nrow(corpus)))
  }

  haystack <- paste(
    corpus$topic %||% "",
    corpus$function_name %||% "",
    corpus$chunk_text %||% "",
    sep = " "
  )
  haystack <- tolower(haystack)

  vapply(haystack, function(text) {
    hits <- sum(vapply(keywords, grepl, logical(1), x = text, fixed = TRUE))
    hits / length(keywords)
  }, numeric(1))
}

parameter_hint_score <- function(query, corpus) {
  lower <- tolower(normalize_text(query))
  score <- rep(0, nrow(corpus))
  chunk_text <- tolower(corpus$chunk_text %||% "")

  asks_for_groups <- grepl("\\bgroup(s)?\\b|\\barm(s)?\\b|\\btreatment(s)?\\b", lower)
  asks_for_stages <- grepl("\\bstage(s)?\\b|\\btwo[ -]?stage\\b|\\bthree[ -]?stage\\b|\\b[23] stages\\b", lower)

  if (asks_for_groups) {
    score <- score + ifelse(grepl("\\bk\\b", chunk_text) & grepl("experimental treatment|arm|group", chunk_text), 0.08, 0)
  }

  if (asks_for_stages) {
    score <- score + ifelse(grepl("\\bj\\b", chunk_text) & grepl("stage", chunk_text), 0.08, 0)
  }

  score
}

retrieve_chunks <- function(
  query,
  index,
  config = rag_config(),
  top_k = config$retrieval_top_k,
  query_embedding = NULL,
  rewrite_fun = rewrite_query_with_llm,
  log_fun = NULL
) {
  if (nrow(index$corpus) == 0 || nrow(index$embeddings) == 0) {
    return(tibble::tibble())
  }

  call_logger(log_fun, "Starting retrieval over the indexed MAMS corpus.", progress = 0.10)
  query_details <- build_retrieval_query_details(
    query,
    config = config,
    rewrite_fun = rewrite_fun,
    log_fun = log_fun
  )
  expanded_query <- query_details$combined

  if (is.null(query_embedding)) {
    query_embedding <- embed_texts(
      expanded_query,
      model = config$ollama_embed_model,
      server = config$ollama_base_url,
      log_fun = log_fun,
      context = "retrieval query"
    )
  }

  call_logger(log_fun, "Scoring indexed chunks against the retrieval query.", progress = 0.35)
  query_vector <- as.numeric(query_embedding[1, ])
  raw_score <- cosine_similarity(index$embeddings, query_vector)
  lexical_score <- lexical_overlap_score(expanded_query, index$corpus)
  parameter_score <- parameter_hint_score(expanded_query, index$corpus)
  score <- raw_score * docs_bias_multiplier(index$corpus$source_type, config$docs_bias) +
    (0.12 * lexical_score) +
    parameter_score

  dplyr::bind_cols(
    index$corpus,
    tibble::tibble(
      raw_score = raw_score,
      lexical_score = lexical_score,
      parameter_score = parameter_score,
      score = score
    )
  ) |>
    dplyr::arrange(dplyr::desc(score), dplyr::desc(raw_score)) |>
    dplyr::slice_head(n = top_k) |>
    dplyr::mutate(citation_id = paste0("C", dplyr::row_number())) |>
    (\(result) {
      call_logger(log_fun, sprintf("Retrieved the top %s evidence chunk(s).", nrow(result)), progress = 0.45)
      attr(result, "query_details") <- query_details
      result
    })()
}

build_mams_index_from_cran <- function(config = rag_config()) {
  corpus_bundle <- download_and_extract_mams_corpus(config)
  index <- build_embedding_index(corpus_bundle$corpus, config)
  index$metadata$source_url <- corpus_bundle$source_url
  index$metadata$source_tarball <- corpus_bundle$tarball

  save_index(index, config)
  index
}

extract_retrieved_functions <- function(retrieved_chunks) {
  unique(stats::na.omit(retrieved_chunks$function_name))
}

number_words <- function() {
  c(
    one = 1L, two = 2L, three = 3L, four = 4L, five = 5L,
    six = 6L, seven = 7L, eight = 8L, nine = 9L, ten = 10L
  )
}

parse_number_token <- function(token) {
  token <- tolower(trimws(token))
  if (grepl("^[0-9]+$", token)) {
    return(as.integer(token))
  }

  words <- number_words()
  if (token %in% names(words)) {
    return(unname(words[[token]]))
  }

  NA_integer_
}

extract_requested_design_values <- function(question) {
  lower <- tolower(normalize_text(question))

  extract_value <- function(pattern) {
    match <- regexec(pattern, lower, perl = TRUE)
    groups <- regmatches(lower, match)[[1]]
    if (length(groups) >= 2L) {
      return(parse_number_token(groups[2]))
    }
    NA_integer_
  }

  groups <- extract_value("\\b([a-z0-9]+)\\s+(group|groups|arm|arms|treatment|treatments)\\b")
  stages <- extract_value("\\b([a-z0-9]+)[ -]stage\\b")
  if (is.na(stages)) {
    stages <- extract_value("\\b([a-z0-9]+)\\s+stages\\b")
  }

  list(groups = groups, stages = stages)
}

build_interpretation_summary <- function(question, retrieved_chunks, config = rag_config()) {
  requested <- extract_requested_design_values(question)
  chunk_text <- tolower(paste(retrieved_chunks$chunk_text %||% "", collapse = "\n"))

  group_mapping <- if (is.na(requested$groups)) {
    "No explicit groups/arms count detected."
  } else if (grepl("\\bk\\b.*experimental treatment|experimental treatment.*\\bk\\b", chunk_text)) {
    sprintf("%s groups/arms detected -> likely maps to K, where docs indicate K is the number of experimental treatments.", requested$groups)
  } else {
    sprintf("%s groups/arms detected -> likely relates to K, but the retrieved context did not clearly restate the K definition.", requested$groups)
  }

  stage_mapping <- if (is.na(requested$stages)) {
    "No explicit stage count detected."
  } else if (grepl("\\bj\\b.*stage|stage.*\\bj\\b", chunk_text)) {
    sprintf("%s-stage request detected -> likely maps to J = %s, and retrieved context indicates J is the number of stages.", requested$stages, requested$stages)
  } else {
    sprintf("%s-stage request detected -> likely relates to J = %s, but the retrieved context did not clearly restate the J definition.", requested$stages, requested$stages)
  }

  rewrite_status <- if (isTRUE(config$query_rewrite_enabled)) {
    sprintf("Query rewrite enabled -> using `%s` when available.", config$ollama_rewrite_model %||% config$ollama_chat_model)
  } else {
    "Query rewrite disabled."
  }

  list(
    groups = group_mapping,
    stages = stage_mapping,
    rewrite = rewrite_status
  )
}

is_code_request <- function(question) {
  grepl("\\b(code|example|snippet|show me|how do i)\\b", tolower(question))
}

format_context_for_prompt <- function(retrieved_chunks) {
  if (nrow(retrieved_chunks) == 0) {
    return("No supporting context was retrieved.")
  }

  entries <- lapply(seq_len(nrow(retrieved_chunks)), function(i) {
    chunk <- retrieved_chunks[i, ]
    paste(
      sprintf("[%s] type=%s topic=%s function=%s file=%s", chunk$citation_id, chunk$source_type, chunk$topic, chunk$function_name %||% "n/a", chunk$source_file),
      chunk$chunk_text,
      sep = "\n"
    )
  })

  paste(unlist(entries, use.names = FALSE), collapse = "\n\n")
}

build_reasoning_hints <- function(question, retrieved_chunks) {
  requested <- extract_requested_design_values(question)
  hints <- c(
    "You may synthesize a simple example from documented parameter meanings even when the retrieved context does not contain the exact same numeric example.",
    "Do not refuse just because the docs do not show the exact requested numbers."
  )

  if (!is.na(requested$groups)) {
    hints <- c(
      hints,
      sprintf("The user asked for %s groups/arms/treatments. In MAMS documentation this often maps to parameter K, but say explicitly if the docs define K as experimental treatments rather than total groups including control.", requested$groups)
    )
  }

  if (!is.na(requested$stages)) {
    hints <- c(
      hints,
      sprintf("The user asked for a %s-stage design. In MAMS documentation this often maps to parameter J = %s.", requested$stages, requested$stages)
    )
  }

  if (any(grepl("\\bk\\b.*experimental treatment|experimental treatment.*\\bk\\b", tolower(retrieved_chunks$chunk_text %||% "")))) {
    hints <- c(hints, "Retrieved context indicates that K refers to the number of experimental treatments.")
  }

  if (any(grepl("\\bj\\b.*stage|stage.*\\bj\\b", tolower(retrieved_chunks$chunk_text %||% "")))) {
    hints <- c(hints, "Retrieved context indicates that J refers to the number of stages.")
  }

  paste(unique(hints), collapse = "\n")
}

build_answer_prompt <- function(question, retrieved_chunks) {
  requested_code <- is_code_request(question)
  functions <- extract_retrieved_functions(retrieved_chunks)
  functions_line <- if (length(functions) == 0) "No function names were detected in retrieval." else paste(functions, collapse = ", ")
  reasoning_hints <- build_reasoning_hints(question, retrieved_chunks)

  paste(
    "You are helping a user understand the R package MAMS.",
    "Answer only from the retrieved context below.",
    "If the evidence is weak or incomplete, say that clearly.",
    "Use inline citations like [C1] and [C2] for every substantive claim.",
    reasoning_hints,
    "Return your answer in this exact structure:",
    "ANSWER:",
    "<short answer with citations>",
    "CODE:",
    if (requested_code) "<an R example, or 'None'>" else "None",
    "FUNCTIONS:",
    "<comma-separated cited MAMS functions or None>",
    "",
    sprintf("User question: %s", question),
    sprintf("Retrieved function hints: %s", functions_line),
    "Retrieved context:",
    format_context_for_prompt(retrieved_chunks),
    sep = "\n"
  )
}

parse_model_response <- function(text) {
  text <- normalize_text(text)

  extract_section <- function(label, fallback = "") {
    pattern <- sprintf("(?s)%s:\\s*(.*?)($|\\n(?:ANSWER|CODE|FUNCTIONS):)", label)
    match <- regexec(pattern, text, perl = TRUE, ignore.case = TRUE)
    groups <- regmatches(text, match)[[1]]
    if (length(groups) >= 2L) {
      return(trimws(groups[2]))
    }

    fallback
  }

  list(
    answer = extract_section("ANSWER", fallback = text),
    example_code = extract_section("CODE", fallback = ""),
    functions = extract_section("FUNCTIONS", fallback = "")
  )
}

apply_low_evidence_guard <- function(answer_text, evidence, threshold) {
  if (is.na(evidence) || evidence >= threshold) {
    return(answer_text)
  }

  note <- "Evidence is weak for this answer, so treat it as a tentative interpretation of the retrieved material."
  paste(note, answer_text, sep = "\n\n")
}

extract_cited_chunks <- function(answer_text, retrieved_chunks) {
  citation_matches <- gregexpr("\\[C[0-9]+\\]", answer_text, perl = TRUE)
  ids <- unique(gsub("[\\[\\]]", "", unlist(regmatches(answer_text, citation_matches), use.names = FALSE)))

  if (length(ids) == 0) {
    return(retrieved_chunks[0, , drop = FALSE])
  }

  retrieved_chunks[retrieved_chunks$citation_id %in% ids, , drop = FALSE]
}

generate_answer <- function(question, index, config = rag_config(), log_fun = NULL) {
  call_logger(log_fun, "Starting answer generation.", progress = 0.05)
  retrieved <- retrieve_chunks(question, index, config = config, log_fun = log_fun)
  query_details <- attr(retrieved, "query_details") %||% list(
    original = normalize_text(question),
    rewritten = "",
    heuristic = heuristic_query_expansion(question),
    combined = prepare_retrieval_query(question, config = config, log_fun = log_fun)
  )
  interpretation <- build_interpretation_summary(question, retrieved, config = config)
  evidence <- if (nrow(retrieved) == 0) NA_real_ else max(retrieved$raw_score, na.rm = TRUE)

  call_logger(log_fun, "Checking Ollama connectivity for answer generation.", progress = 0.55)
  ping <- ollama_ping(config$ollama_base_url)
  if (!isTRUE(ping$reachable)) {
    call_logger(log_fun, "Ollama is not reachable; returning retrieved evidence without a generated answer.", progress = 0.65)
    return(list(
      status = "ollama_unavailable",
      answer = "Ollama is not reachable, so the app cannot generate a model answer right now. The retrieved context is still shown for inspection.",
      example_code = "",
      citations = retrieved,
      retrieved = retrieved,
      evidence = evidence,
      query_details = query_details,
      interpretation = interpretation,
      debug = list(
        retrieval_query = query_details$combined,
        chat_model = config$ollama_chat_model,
        embed_model = config$ollama_embed_model,
        raw_model_output = ""
      )
    ))
  }

  if (!ollama_model_installed(config$ollama_chat_model, config$ollama_base_url)) {
    call_logger(log_fun, sprintf("Chat model `%s` is not installed.", config$ollama_chat_model), progress = 0.65)
    return(list(
      status = "chat_model_missing",
      answer = paste(
        sprintf("The configured chat model `%s` is not installed in Ollama.", config$ollama_chat_model),
        sprintf("Install it with `ollama pull %s` and ask again.", config$ollama_chat_model),
        "The retrieved context is still shown so you can inspect the evidence.",
        sep = " "
      ),
      example_code = "",
      citations = retrieved,
      retrieved = retrieved,
      evidence = evidence,
      query_details = query_details,
      interpretation = interpretation,
      debug = list(
        retrieval_query = query_details$combined,
        chat_model = config$ollama_chat_model,
        embed_model = config$ollama_embed_model,
        raw_model_output = ""
      )
    ))
  }

  call_logger(log_fun, sprintf("Building the answer prompt for `%s`.", config$ollama_chat_model), progress = 0.70)
  prompt <- build_answer_prompt(question, retrieved)
  model_text <- query_model(
    prompt,
    model = config$ollama_chat_model,
    server = config$ollama_base_url,
    log_fun = log_fun,
    context = "answer generation"
  )
  call_logger(log_fun, "Parsing the model response and extracting answer sections.", progress = 0.90)
  parsed <- parse_model_response(model_text)
  guarded_answer <- apply_low_evidence_guard(parsed$answer, evidence, config$low_evidence_threshold)
  cited <- extract_cited_chunks(guarded_answer, retrieved)

  if (nrow(cited) == 0) {
    call_logger(log_fun, "No inline citations were detected in the answer; falling back to the retrieved chunk set.", progress = 0.95)
    cited <- retrieved
  }

  call_logger(log_fun, "Answer generation complete.", progress = 1.00)
  list(
    status = "ok",
    answer = guarded_answer,
    example_code = if (identical(trimws(parsed$example_code), "None")) "" else parsed$example_code,
    citations = cited,
    retrieved = retrieved,
    evidence = evidence,
    raw_model_output = model_text,
    query_details = query_details,
    interpretation = interpretation,
    debug = list(
      retrieval_query = query_details$combined,
      chat_model = config$ollama_chat_model,
      embed_model = config$ollama_embed_model,
      raw_model_output = model_text
    )
  )
}

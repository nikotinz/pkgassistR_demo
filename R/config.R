rag_config <- function() {
  list(
    package_name = "MAMS",
    cran_repo = "https://cran.r-project.org",
    ollama_base_url = Sys.getenv("OLLAMA_BASE_URL", unset = "http://localhost:11434"),
    ollama_chat_model = Sys.getenv("OLLAMA_CHAT_MODEL", unset = "gemma4:e2b"),
    ollama_rewrite_model = Sys.getenv("OLLAMA_REWRITE_MODEL", unset = Sys.getenv("OLLAMA_CHAT_MODEL", unset = "gemma4:e2b")),
    ollama_embed_model = Sys.getenv("OLLAMA_EMBED_MODEL", unset = "embeddinggemma"),
    ollama_embed_fallback_model = "all-minilm",
    mams_version = trimws(Sys.getenv("MAMS_VERSION", unset = "")),
    index_dir = normalizePath(Sys.getenv("INDEX_DIR", unset = file.path("data", "index")), winslash = "/", mustWork = FALSE),
    source_dir = normalizePath(file.path("data", "source"), winslash = "/", mustWork = FALSE),
    llm_trace_enabled = tolower(Sys.getenv("LLM_FILE_TRACE_ENABLED", unset = "false")) %in% c("true", "t", "1", "yes", "y"),
    llm_trace_dir = normalizePath(Sys.getenv("LLM_FILE_TRACE_DIR", unset = file.path("data", "logs")), winslash = "/", mustWork = FALSE),
    llm_trace_max_chars = as.integer(Sys.getenv("LLM_FILE_TRACE_MAX_CHARS", unset = "1200")),
    retrieval_top_k = as.integer(Sys.getenv("RETRIEVAL_TOP_K", unset = "6")),
    query_rewrite_enabled = tolower(Sys.getenv("QUERY_REWRITE_ENABLED", unset = "true")) %in% c("true", "t", "1", "yes", "y"),
    docs_bias = as.numeric(Sys.getenv("DOCS_BIAS", unset = "1.15")),
    low_evidence_threshold = as.numeric(Sys.getenv("LOW_EVIDENCE_THRESHOLD", unset = "0.22"))
  )
}

index_file_path <- function(config = rag_config()) {
  file.path(config$index_dir, "mams_index.rds")
}

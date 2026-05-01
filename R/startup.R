app_startup_status <- function(config = rag_config(), ping_fun = ollama_ping, model_status_fun = ollama_model_installed) {
  index_path <- index_file_path(config)
  index_ready <- file.exists(index_path)
  package_version <- NA_character_

  if (index_ready) {
    package_version <- tryCatch(
      {
        index <- readRDS(index_path)
        index$metadata$package_version %||% NA_character_
      },
      error = function(...) NA_character_
    )
  }

  ollama <- ping_fun(config$ollama_base_url)
  chat_model_installed <- FALSE
  embed_model_installed <- FALSE

  if (isTRUE(ollama$reachable)) {
    chat_model_installed <- model_status_fun(config$ollama_chat_model, config$ollama_base_url)
    embed_model_installed <- model_status_fun(config$ollama_embed_model, config$ollama_base_url)
  }

  list(
    index_ready = index_ready,
    index_file = index_path,
    package_version = package_version,
    ollama = ollama,
    chat_model_installed = chat_model_installed,
    embed_model_installed = embed_model_installed
  )
}

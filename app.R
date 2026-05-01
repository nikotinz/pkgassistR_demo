source("R/load_project.R")
source_project_r()

config <- rag_config()

ui <- shiny::fluidPage(
  theme = bslib::bs_theme(
    version = 5,
    bootswatch = "sandstone",
    primary = "#0f5c5c",
    secondary = "#dd6b20",
    bg = "#f5f0e6",
    fg = "#132a32"
  ),
  shiny::tags$head(
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = "www/styles.css")
  ),
  shiny::titlePanel("MAMS Local RAG Demo"),
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      width = 4,
      shiny::helpText("Ask questions about the MAMS package and inspect the retrieved evidence."),
      shiny::textAreaInput(
        inputId = "question",
        label = "Question",
        rows = 6,
        placeholder = "Example: Show me a simple MAMS usage example for a two-stage design."
      ),
      shiny::numericInput(
        inputId = "top_k",
        label = "Retrieved chunks",
        value = config$retrieval_top_k,
        min = 2,
        max = 12,
        step = 1
      ),
      shiny::actionButton("ask", "Ask MAMS", class = "btn-primary"),
      shiny::actionButton("reload_index", "Reload Index"),
      shiny::actionButton("refresh_status", "Refresh Status"),
      shiny::hr(),
      shiny::h4("Runtime Status"),
      shiny::uiOutput("status_panel"),
      shiny::hr(),
      shiny::h4("Settings"),
      shiny::verbatimTextOutput("settings_text"),
      shiny::hr(),
      shiny::h4("Activity"),
      shiny::verbatimTextOutput("activity_text")
    ),
    shiny::mainPanel(
      width = 8,
      shiny::tabsetPanel(
        shiny::tabPanel("Answer", shiny::uiOutput("answer_panel")),
        shiny::tabPanel("Citations", shiny::tableOutput("citations_table")),
        shiny::tabPanel("Retrieved Context", shiny::uiOutput("retrieved_context")),
        shiny::tabPanel("Debug", shiny::uiOutput("debug_panel"))
      )
    )
  )
)

server <- function(input, output, session) {
  status_state <- shiny::reactiveVal(app_startup_status(config))
  index_state <- shiny::reactiveVal(load_index_if_available(config))
  answer_state <- shiny::reactiveVal(NULL)
  trace_state <- shiny::reactiveVal("Waiting for a question.")

  refresh_status <- function() {
    status_state(app_startup_status(config))
  }

  shiny::observeEvent(input$refresh_status, {
    refresh_status()
  })

  shiny::observeEvent(input$reload_index, {
    index_state(load_index_if_available(config))
    refresh_status()
  })

  shiny::observeEvent(input$ask, {
    shiny::req(nzchar(trimws(input$question)))
    trace_lines <- character()

    logger <- function(message, progress = NULL) {
      trace_lines <<- c(trace_lines, format_trace_entry(message))
      trace_state(paste(trace_lines, collapse = "\n"))

      progress_value <- progress %||% 0.5
      progress_value <- max(0, min(1, progress_value))
      shiny::setProgress(
        value = progress_value,
        message = "Working on your question",
        detail = message
      )
    }

    trace_state("Starting request...")
    shiny::withProgress(message = "Working on your question", value = 0, {
      app_index <- index_state()
      if (is.null(app_index)) {
        logger("Cannot answer yet because the local index is missing.", progress = 1.00)
        answer_state(
          list(
            status = "missing_index",
            answer = "The local index is not ready yet. Run `Rscript scripts/build_index.R` first.",
            example_code = "",
            citations = tibble::tibble(),
            retrieved = tibble::tibble(),
            evidence = NA_real_,
            query_details = list(
              original = input$question,
              rewritten = "",
              heuristic = "",
              combined = input$question
            ),
            interpretation = list(
              groups = "No interpretation available because the index is missing.",
              stages = "No interpretation available because the index is missing.",
              rewrite = sprintf("Query rewrite configured with `%s`.", config$ollama_rewrite_model %||% config$ollama_chat_model)
            ),
            debug = list(
              retrieval_query = input$question,
              chat_model = config$ollama_chat_model,
              embed_model = config$ollama_embed_model,
              raw_model_output = "",
              trace = trace_lines
            )
          )
        )
        return()
      }

      local_config <- config
      local_config$retrieval_top_k <- as.integer(input$top_k)

      result <- generate_answer(input$question, app_index, local_config, log_fun = logger)
      result$debug$trace <- trace_lines
      answer_state(result)
      refresh_status()
    })
  })

  output$status_panel <- shiny::renderUI({
    status <- status_state()
    shiny::tagList(
      status_badge("Index", if (isTRUE(status$index_ready)) "ready" else "missing"),
      status_badge("Ollama", if (isTRUE(status$ollama$reachable)) "reachable" else "offline"),
      status_badge("Chat model", if (isTRUE(status$chat_model_installed)) "installed" else "missing"),
      status_badge("Embed model", if (isTRUE(status$embed_model_installed)) "installed" else "missing"),
      shiny::tags$p(class = "status-line", sprintf("Index file: %s", status$index_file)),
      shiny::tags$p(class = "status-line", sprintf("Indexed package version: %s", status$package_version %||% "unknown")),
      shiny::tags$p(class = "status-line", sprintf("Ollama version: %s", status$ollama$version %||% "unknown"))
    )
  })

  output$settings_text <- shiny::renderText({
    jsonlite::toJSON(
      list(
        ollama_base_url = config$ollama_base_url,
        chat_model = config$ollama_chat_model,
        rewrite_model = config$ollama_rewrite_model,
        embed_model = config$ollama_embed_model,
        index_dir = config$index_dir,
        llm_file_trace_enabled = config$llm_trace_enabled,
        llm_trace_file = llm_trace_file_path(config)
      ),
      auto_unbox = TRUE,
      pretty = TRUE
    )
  })

  output$activity_text <- shiny::renderText({
    trace_state()
  })

  output$answer_panel <- shiny::renderUI({
    answer <- answer_state()
    if (is.null(answer)) {
      return(
        shiny::tags$div(
          class = "answer-card",
          shiny::tags$h3("Ready for questions"),
          shiny::tags$p("This tab will show the model answer, the evidence note, and any generated example code after you ask a question.")
        )
      )
    }

    shiny::tagList(
      shiny::tags$div(
        class = "answer-card",
        shiny::tags$h3("Answer"),
        render_text_block(answer$answer),
        shiny::tags$p(class = "status-line", explain_evidence_score(answer$evidence))
      ),
      shiny::tags$div(
        class = "answer-card",
        shiny::tags$h3("Example Code"),
        if (nzchar(answer$example_code %||% "")) {
          shiny::tags$pre(class = "chunk-text", answer$example_code)
        } else {
          shiny::tags$p("No draft example code was returned for the current answer.")
        }
      )
    )
  })

  output$citations_table <- shiny::renderTable({
    answer <- answer_state()
    if (is.null(answer)) {
      return(tibble::tibble())
    }

    citations <- answer$citations %||% tibble::tibble()
    if (nrow(citations) == 0) {
      return(tibble::tibble())
    }

    citations |>
      dplyr::transmute(
        citation = citation_id,
        type = source_type,
        topic = topic,
        function_name = function_name,
        source_file = source_file,
        score = round(score, 3)
      )
  })

  output$retrieved_context <- shiny::renderUI({
    answer <- answer_state()
    if (is.null(answer)) {
      return(shiny::tags$p("Retrieved chunks will appear here once a query has been processed."))
    }

    retrieved <- answer$retrieved %||% tibble::tibble()
    if (nrow(retrieved) == 0) {
      return(shiny::tags$p("Retrieved chunks will appear here once a query has been processed."))
    }

    shiny::tagList(lapply(seq_len(nrow(retrieved)), function(i) {
      chunk <- retrieved[i, ]
      shiny::tags$div(
        class = "chunk-card",
        shiny::tags$div(
          class = "chunk-meta",
          sprintf(
            "%s | %s | %s | score %.3f",
            chunk$citation_id,
            chunk$source_type,
            chunk$topic,
            chunk$score
          )
        ),
        shiny::tags$div(
          class = "chunk-meta",
          sprintf("Source: %s", chunk$source_file)
        ),
        shiny::tags$pre(class = "chunk-text", chunk$chunk_text)
      )
    }))
  })

  output$debug_scores_table <- shiny::renderTable({
    answer <- answer_state()
    if (is.null(answer)) {
      return(tibble::tibble())
    }

    retrieved <- answer$retrieved %||% tibble::tibble()
    if (nrow(retrieved) == 0) {
      return(tibble::tibble())
    }

    retrieved |>
      dplyr::transmute(
        citation = citation_id,
        topic = topic,
        raw_score = round(raw_score, 3),
        lexical = round(lexical_score, 3),
        parameter = round(parameter_score, 3),
        final_score = round(score, 3)
      )
  })

  output$debug_panel <- shiny::renderUI({
    answer <- answer_state()
    if (is.null(answer)) {
      return(shiny::tags$p("Debug information will appear here after a question has been processed."))
    }

    query_details <- answer$query_details %||% list()
    interpretation <- answer$interpretation %||% list()
    trace_lines <- answer$debug$trace %||% character()

    shiny::tagList(
      shiny::tags$div(
        class = "answer-card",
        shiny::tags$h3("Trace"),
        shiny::tags$pre(class = "chunk-text", if (length(trace_lines) == 0) "No trace is available yet." else paste(trace_lines, collapse = "\n"))
      ),
      shiny::tags$div(
        class = "answer-card",
        shiny::tags$h3("Interpretation Summary"),
        shiny::tags$p(class = "status-line", interpretation$groups %||% "No group mapping detected."),
        shiny::tags$p(class = "status-line", interpretation$stages %||% "No stage mapping detected."),
        shiny::tags$p(class = "status-line", interpretation$rewrite %||% "No rewrite status available.")
      ),
      shiny::tags$div(
        class = "answer-card",
        shiny::tags$h3("Retrieval Query"),
        shiny::tags$p(class = "status-line", "Original question"),
        shiny::tags$pre(class = "chunk-text", query_details$original %||% ""),
        shiny::tags$p(class = "status-line", "LLM rewrite"),
        shiny::tags$pre(class = "chunk-text", query_details$rewritten %||% ""),
        shiny::tags$p(class = "status-line", "Added heuristic hints"),
        shiny::tags$pre(class = "chunk-text", query_details$heuristic %||% ""),
        shiny::tags$p(class = "status-line", "Combined retrieval query"),
        shiny::tags$pre(class = "chunk-text", query_details$combined %||% "")
      ),
      shiny::tags$div(
        class = "answer-card",
        shiny::tags$h3("Scoring"),
        shiny::tags$p(class = "status-line", explain_evidence_score(answer$evidence)),
        shiny::tableOutput("debug_scores_table")
      ),
      shiny::tags$div(
        class = "answer-card",
        shiny::tags$h3("Model Output"),
        shiny::tags$p(class = "status-line", sprintf("Chat model: %s", answer$debug$chat_model %||% config$ollama_chat_model)),
        shiny::tags$p(class = "status-line", sprintf("Embedding model: %s", answer$debug$embed_model %||% config$ollama_embed_model)),
        shiny::tags$p(class = "status-line", sprintf("File trace: %s", if (isTRUE(config$llm_trace_enabled)) llm_trace_file_path(config) else "disabled")),
        shiny::tags$pre(class = "chunk-text", answer$debug$raw_model_output %||% "")
      )
    )
  })
}

shiny::shinyApp(ui = ui, server = server)

# pkgassistR_demo

Local RAG demo for the `MAMS` R package using Shiny and a local Ollama runtime.

## What this project does

- Downloads the public `MAMS` source package from CRAN.
- Extracts package docs and source into a normalized corpus.
- Builds local embeddings with Ollama through `rollama`.
- Serves question answering and draft code examples in a Shiny app.
- Shows citations and retrieved chunks so the demo stays inspectable.

## Current state

The code scaffold is in place, but this shell does not currently have `R` or `Ollama` on `PATH`, so setup, indexing, and tests have not been executed here yet.

## Prerequisites

- Windows with `R` 4.4 or newer
- Git
- [Ollama](https://ollama.com/download/windows)
- Enough local RAM for a small chat model and an embedding model

Recommended Ollama models for this project:

- Chat: `gemma4:e2b`
- Embeddings: `embeddinggemma`
- Embedding fallback: `all-minilm`

Important:

- A chat model like `gemma4:e2b` is not an embedding model.
- `Rscript scripts/build_index.R` needs an embedding model such as `embeddinggemma`.
- This project now defaults to `gemma4:e2b` for answer generation.
- The app can also use the local chat model to rewrite user questions into `MAMS` terminology before retrieval.

## Quick start

1. Copy [`.Renviron.example`](/c:/GIT/MAMS_copilot/.Renviron.example) to `.Renviron` if you want to override defaults.
2. Run `Rscript scripts/setup.R`
3. Pull the local models you want to use:

```powershell
ollama pull gemma4:e2b
ollama pull embeddinggemma
```

4. Build the corpus and index:

```powershell
Rscript scripts/build_index.R
```

5. Start the app:

```powershell
Rscript scripts/run_app.R
```

## Development tracing

If you want persistent request/response tracing while developing, enable the file trace in `.Renviron`:

```env
LLM_FILE_TRACE_ENABLED=true
LLM_FILE_TRACE_DIR=data/logs
LLM_FILE_TRACE_MAX_CHARS=1200
```

When enabled, the app writes compact JSONL records for embedding and chat calls to:

- [data/logs/llm_trace.jsonl](/c:/GIT/MAMS_copilot/data/logs/llm_trace.jsonl)

Each record includes:

- timestamp
- event type (`embedding` or `chat`)
- model and context
- latency
- truncated request preview
- truncated response preview

If you see an error like `there is no package called 'dplyr'`, the project dependencies were not installed yet or setup was interrupted. Rerun:

```powershell
Rscript scripts/setup.R
```

## Project layout

- [app.R](/c:/GIT/MAMS_copilot/app.R): Shiny entrypoint
- [R/](/c:/GIT/MAMS_copilot/R): corpus, retrieval, prompt, and startup helpers
- [scripts/](/c:/GIT/MAMS_copilot/scripts): setup, build, run, and test scripts
- [tests/testthat/](/c:/GIT/MAMS_copilot/tests/testthat): deterministic tests

## Notes

- v1 keeps the index in an RDS file instead of a vector database.
- Retrieval favors documentation over raw source to reduce noisy answers.
- Retrieval now combines embeddings, lexical overlap, heuristic terminology expansion, and optional local query rewriting.
- Generated code should be treated as a draft and checked before use.
- `renv` was intentionally removed from the default setup path to keep the demo lightweight. If you want stricter reproducibility later, we can add it back once the workflow is stable.

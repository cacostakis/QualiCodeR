# Helpers for the AI coding page. Ollama only, so the text stays on this computer.

# Ollama model tags that run on ollama.com's servers instead of this computer,
# for example "gemma4:31b-cloud" or "minimax-m3.1-flash:cloud".
qc_is_cloud_model <- function(x) grepl("(^|[:-])cloud$", x)

# Ask Ollama which models are installed. Returns list(ok, models, error).
qc_ollama_check <- function(base_url = "http://localhost:11434") {
  models <- tryCatch({
    m <- ellmer::models_ollama(base_url = base_url)
    as.character(if ("id" %in% names(m)) m$id else m[[1]])
  }, error = function(e) NULL)
  if (is.null(models)) {                             # fallback: ask Ollama directly
    models <- tryCatch({
      r <- httr2::request(paste0(base_url, "/api/tags")) |>
        httr2::req_timeout(5) |> httr2::req_perform()
      vapply(httr2::resp_body_json(r)$models, function(x) x$name, character(1))
    }, error = function(e) NULL)
  }
  if (is.null(models))
    return(list(ok = FALSE, models = character(0), error = paste0("Could not reach Ollama at ", base_url)))
  list(ok = TRUE, models = sort(unique(models)), error = NULL)
}
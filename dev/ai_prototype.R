# =====================================================================
# QualiCodeR - STEP 1 PROTOTYPE: AI open coding, console only
# Needs the packages: ellmer, dplyr, tibble, purrr, stringr, httr2
# Source of the ellmer calls: https://ellmer.tidyverse.org (chat_ollama, models_ollama, chat_structured)
# Background knowledge (not from the ellmer docs): the idea of letting R, not the model, find quote positions.
# =====================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---- 1. WHICH OLLAMA MODELS ARE INSTALLED? --------------------------
qc_ollama_models <- function(base_url = "http://localhost:11434") {
  out <- tryCatch({
    m <- ellmer::models_ollama(base_url = base_url)
    if ("id" %in% names(m)) m$id else m[[1]]
  }, error = function(e) NULL)
  if (is.null(out)) {                                   # fallback: ask Ollama directly
    out <- tryCatch({
      r <- httr2::request(paste0(base_url, "/api/tags")) |>
        httr2::req_timeout(5) |> httr2::req_perform()
      vapply(httr2::resp_body_json(r)$models, function(x) x$name, character(1))
    }, error = function(e) NULL)
  }
  if (is.null(out)) {
    message("Could not reach Ollama at ", base_url, ". Is it installed and running?")
    return(character(0))
  }
  sort(as.character(out))
}

# ---- 2. CUT DOCUMENTS INTO SMALL CHUNKS (with positions) ------------
# docs needs the columns qcoder_file_name and qcoder_text (as in the project file's `files`).
# Ollama models default to a SMALL context (ellmer's docs say 2048 tokens), so chunks are small.
qc_split_long <- function(txt, s, e, limit) {            # break one long stretch at spaces
  out <- list()
  while (e - s + 1 > limit) {
    window <- stringr::str_sub(txt, s, s + limit - 1)
    sp  <- stringr::str_locate_all(window, "\\s")[[1]][, "start"]
    cut <- if (length(sp) == 0) limit else max(sp)
    out[[length(out) + 1]] <- c(s, s + cut - 1)
    s <- s + cut
  }
  out[[length(out) + 1]] <- c(s, e)
  out
}

qc_chunk_one <- function(txt, limit) {
  segs <- stringr::str_locate_all(txt, "[^\n]+")[[1]]    # the sentence lines and where they sit
  if (nrow(segs) == 0) return(list())
  units <- list()
  for (k in seq_len(nrow(segs))) units <- c(units, qc_split_long(txt, segs[k, 1], segs[k, 2], limit))
  chunks <- list(); cur <- NULL
  for (u in units) {
    if (is.null(cur)) cur <- u
    else if (u[2] - cur[1] + 1 <= limit) cur[2] <- u[2]
    else { chunks[[length(chunks) + 1]] <- cur; cur <- u }
  }
  chunks[[length(chunks) + 1]] <- cur
  chunks
}

qc_chunk_docs <- function(docs, chunk_chars = 900, min_chars = 40) {
  out <- purrr::map(seq_len(nrow(docs)), function(i) {
    txt <- docs$qcoder_text[i]
    if (is.na(txt) || !nzchar(txt)) return(NULL)
    ch <- qc_chunk_one(txt, chunk_chars)
    if (length(ch) == 0) return(NULL)
    tibble::tibble(qcoder_file_name = docs$qcoder_file_name[i],
                   start = vapply(ch, `[`, numeric(1), 1),
                   end   = vapply(ch, `[`, numeric(1), 2)) |>
      dplyr::mutate(text = stringr::str_sub(txt, start, end))   # str_sub counts characters, the same way on every computer
  })
  dplyr::bind_rows(out) |> dplyr::filter(nchar(trimws(text)) >= min_chars)
}

# ---- 3. FIND A QUOTE IN THE TEXT (R does this, not the model) -------
# Positions are 1-based with an INCLUSIVE end, the same as the app: quote = substr(text, start, end).
qc_locate_quote <- function(text, quote, used_starts = integer()) {
  none  <- tibble::tibble(start = NA_integer_, end = NA_integer_, match = "not_found", n_matches = 0L)
  quote <- trimws(quote)
  if (is.na(quote) || !nzchar(quote)) return(none)

  # (a) exact. If the quote appears several times, take the first spot not already used.
  hits <- stringr::str_locate_all(text, stringr::fixed(quote))[[1]]
  if (nrow(hits) >= 1) {
    pick <- which(!hits[, "start"] %in% used_starts)[1]
    if (is.na(pick)) pick <- 1L
    return(tibble::tibble(start = as.integer(hits[pick, "start"]), end = as.integer(hits[pick, "end"]),
                          match = "exact", n_matches = nrow(hits)))
  }

  # (b) only differences in spaces / line breaks / curly vs straight quote marks. Must match ONE place.
  esc <- function(w) {                                  # stringr (ICU) so curly quotes work on any computer
    w <- stringr::str_replace_all(w, "([\\\\^$.|?*+()\\[\\]{}-])", "\\\\\\1")
    w <- stringr::str_replace_all(w, "['\u2018\u2019]", "['\u2018\u2019]")
    stringr::str_replace_all(w, "[\"\u201c\u201d]", "[\"\u201c\u201d]")
  }
  words   <- strsplit(quote, "\\s+")[[1]]
  pattern <- paste(vapply(words, esc, character(1)), collapse = "\\s+")
  hits <- stringr::str_locate_all(text, pattern)[[1]]
  if (nrow(hits) == 1)
    return(tibble::tibble(start = as.integer(hits[1, "start"]), end = as.integer(hits[1, "end"]),
                          match = "whitespace", n_matches = 1L))
  if (nrow(hits) > 1) return(dplyr::mutate(none, match = "ambiguous", n_matches = nrow(hits)))
  none
}

# ---- 4. THE PROMPT --------------------------------------------------
qc_trunc <- function(x, n = 160) stringr::str_trunc(x, n, ellipsis = "...")

qc_build_prompt <- function(theme, definition, good_codes = NULL, bad_examples = NULL,
                            max_good = 15, max_bad = 6) {
  good <- if (!is.null(good_codes) && nrow(good_codes) > 0) {
    g <- utils::head(good_codes, max_good)
    paste0("\nCODES SO FAR (reuse a name when a passage means the same thing; otherwise make a new, clearly different code):\n",
           paste0("- ", g$code, ifelse(nzchar(g$definition %||% ""), paste0(": ", g$definition), ""), collapse = "\n"), "\n")
  } else ""
  bad <- if (!is.null(bad_examples) && nrow(bad_examples) > 0) {
    b <- utils::tail(bad_examples, max_bad)
    paste0("\nNOT LIKE THIS (the researcher rejected these; do not repeat the mistake):\n",
           paste0("- Quote: \"", qc_trunc(b$quote), "\" coded as \"", b$code, "\" was rejected",
                  ifelse(nzchar(b$reason), paste0(": ", b$reason), ""),
                  ifelse(nzchar(b$note), paste0(" (", b$note, ")"), ""), collapse = "\n"), "\n")
  } else ""
  paste0(
"You are helping a researcher do open qualitative coding of interview or survey text. Codes must come from the text itself.

THEME: ", theme, "
THEME DEFINITION: ", definition, "

Task: from the numbered text chunks you are sent, pick passages that speak to this theme and give each a short code.

Guidance (use judgement; these are preferences, not rigid rules):
- A code name is usually 1 to 6 words, descriptive of what the passage says, not a full sentence. Codes should be easy to tell apart.
- Copy each quote EXACTLY, character for character, from its chunk. Never paraphrase or fix typos.
- A quote is usually 1 to 2 sentences, long enough to carry its explanation. If one sentence is vague on its own (for example \"I don't know\"), include the explanation around it. If the text has odd or missing punctuation, choose a self-contained passage.
- Only use passages that clearly relate to the theme. If nothing fits, return an empty list.
", good, bad)
}

qc_output_type <- function() {
  ellmer::type_object(
    excerpts = ellmer::type_array(
      items = ellmer::type_object(
        chunk = ellmer::type_integer(description = "Number of the chunk the quote comes from"),
        code  = ellmer::type_string(description = "Short descriptive code name, about 1 to 6 words"),
        quote = ellmer::type_string(description = "Exact verbatim text copied from that chunk")
      )
    )
  )
}

# ---- 5. ASK THE MODEL FOR ONE BATCH ---------------------------------
# `existing`: a table with qcoder_file_name, char_start, char_end, code (your codes / earlier accepted ones)
# `ask`: leave NULL to use Ollama. (For testing, pass a function(system, user) that returns a fake answer.)
qc_generate_batch <- function(docs, theme, definition, model, n = 5,
                              good_codes = NULL, bad_examples = NULL, existing = NULL,
                              round = 1L, chunk_chars = 900, n_chunks = 3, ask = NULL,
                              base_url = "http://localhost:11434") {
  if (is.null(ask)) ask <- function(system, user) {
    chat <- tryCatch(
      ellmer::chat_ollama(system_prompt = system, model = model, base_url = base_url,
                          params = ellmer::params(temperature = 0.3)),
      error = function(e) ellmer::chat_ollama(system_prompt = system, model = model, base_url = base_url))
    chat$chat_structured(user, type = qc_output_type())
  }
  chunks <- qc_chunk_docs(docs, chunk_chars)
  if (nrow(chunks) == 0) stop("No text found in the documents.")
  sel <- chunks[sample(nrow(chunks), min(n_chunks, nrow(chunks))), ]
  sel$chunk_no <- seq_len(nrow(sel))

  system <- qc_build_prompt(theme, definition, good_codes, bad_examples)
  user   <- paste0("Propose up to ", n, " quotes with codes.\n\nTEXT CHUNKS\n\n",
                   paste0("[CHUNK ", sel$chunk_no, "]\n", sel$text, collapse = "\n\n"))
  tokens <- ceiling((nchar(system) + nchar(user)) / 4)    # rough guess: about 4 characters per token
  if (tokens > 1700)
    message("Heads up: the prompt is about ", tokens, " tokens. Ollama models often default to 2048, so ",
            "the model may lose the start. Try smaller chunk_chars or n_chunks.")

  raw <- tryCatch(ask(system, user), error = function(e) {
    message("The model's answer could not be used: ", conditionMessage(e))
    list(excerpts = list())
  })
  ex  <- if (!is.null(raw$excerpts)) raw$excerpts else raw
  props <- if (is.data.frame(ex)) ex else purrr::map_dfr(ex, function(e)
    tibble::tibble(chunk = as.integer(e$chunk %||% NA), code = as.character(e$code %||% NA),
                   quote = as.character(e$quote %||% NA)))
  if (nrow(props) == 0) props <- tibble::tibble(chunk = integer(), code = character(), quote = character())

  have <- tibble::tibble(qcoder_file_name = character(), char_start = numeric(), char_end = numeric(), code = character())
  if (!is.null(existing) && nrow(existing) > 0)
    have <- dplyr::bind_rows(have, dplyr::select(existing, dplyr::all_of(names(have))))
  kept <- list(); dropped <- list()
  drop <- function(i, why) dropped[[length(dropped) + 1]] <<-
    tibble::tibble(chunk = props$chunk[i], code = props$code[i], quote = props$quote[i], reason = why)

  for (i in seq_len(nrow(props))) {
    if (length(kept) >= n) break
    code <- trimws(as.character(props$code[i]))
    ch   <- sel[sel$chunk_no == props$chunk[i], ]
    if (is.na(code) || !nzchar(code)) { drop(i, "no code name"); next }
    if (nrow(ch) != 1)                { drop(i, "unknown chunk number"); next }
    used <- have$char_start[have$qcoder_file_name == ch$qcoder_file_name & have$code == code] - ch$start + 1
    loc  <- qc_locate_quote(ch$text, props$quote[i], used)
    if (!loc$match %in% c("exact", "whitespace")) {
      drop(i, if (loc$match == "ambiguous") "quote matches several places" else "quote not found in the text"); next
    }
    s <- ch$start + loc$start - 1; e <- ch$start + loc$end - 1
    if (any(have$qcoder_file_name == ch$qcoder_file_name & have$code == code &
            have$char_start == s & have$char_end == e)) { drop(i, "already coded (same span and code)"); next }
    row <- tibble::tibble(
      segment_id = NA_integer_, qcoder_file_name = ch$qcoder_file_name,
      char_start = as.integer(s), char_end = as.integer(e),
      quote = stringr::str_sub(ch$text, loc$start, loc$end),   # the document's own text, not the model's version
      code = code, comment = "", created = as.character(Sys.time()),
      coder = paste0("AI: ", model), status = "proposed", round = as.integer(round), theme = theme,
      match = loc$match, n_matches = loc$n_matches)
    kept[[length(kept) + 1]] <- row
    have <- dplyr::bind_rows(have, dplyr::select(row, qcoder_file_name, char_start, char_end, code))
  }
  proposed <- dplyr::bind_rows(kept)
  dropped  <- dplyr::bind_rows(dropped)
  message(nrow(props), " proposed by the model, ", nrow(proposed), " kept",
          if (nrow(dropped) > 0) paste0(", ", nrow(dropped), " discarded (",
            paste(names(table(dropped$reason)), table(dropped$reason), sep = ": ", collapse = "; "), ")") else "", ".")
  list(proposed = proposed, dropped = dropped, system_prompt = system, user_prompt = user, tokens_est = tokens)
}

# ---- 6. REVIEW A BATCH IN THE CONSOLE -------------------------------
qc_new_state <- function() list(
  accepted = tibble::tibble(),
  bad      = tibble::tibble(quote = character(), code = character(), reason = character(), note = character()))

qc_good_codes <- function(state) {
  if (is.null(state) || nrow(state$accepted) == 0) return(NULL)
  tibble::tibble(code = unique(state$accepted$code), definition = "")
}

qc_review <- function(batch, state = NULL) {
  if (is.null(state)) state <- qc_new_state()
  reasons <- c("quote does not match the code", "quote too generic or broad",
               "code does not match the theme", "code too generic or broad", "other")
  p <- batch$proposed
  if (nrow(p) == 0) { message("Nothing to review in this batch."); return(state) }
  for (i in seq_len(nrow(p))) {
    cat("\n---- ", i, " of ", nrow(p), " ----\nFile:  ", p$qcoder_file_name[i],
        "\nQuote: \"", p$quote[i], "\"\nCode:  ", p$code[i], "\n", sep = "")
    repeat {
      a <- tolower(trimws(readline("[a] accept   [e] edit code name, then accept   [r] reject   [s] not sure : ")))
      if (a %in% c("a", "e", "r", "s")) break
    }
    if (a %in% c("a", "e")) {
      row <- p[i, ]
      if (a == "e") { nm <- trimws(readline("New code name: ")); if (nzchar(nm)) row$code <- nm }
      row$status <- "accepted"
      state$accepted <- dplyr::bind_rows(state$accepted, row)
    } else if (a == "r") {
      cat(paste0("  ", seq_along(reasons), " = ", reasons, collapse = "\n"), "\n", sep = "")
      r <- suppressWarnings(as.integer(readline("Reason number (Enter to skip): ")))
      note <- if (!is.na(r) && r == 5) trimws(readline("Short note (optional): ")) else ""
      state$bad <- dplyr::bind_rows(state$bad, tibble::tibble(
        quote = p$quote[i], code = p$code[i],
        reason = if (!is.na(r) && r %in% 1:5) reasons[r] else "", note = note))
    }                                                     # "s": dropped completely, nothing recorded
  }
  message("\nSo far: ", nrow(state$accepted), " accepted, ", nrow(state$bad), " rejected.")
  state
}

# ---- 7. THE WHOLE LOOP: generate 5 -> review -> generate 5 ... ------
qc_open_coding <- function(docs, theme, definition, model, state = NULL, ...) {
  if (is.null(state)) state <- qc_new_state()
  round <- 1L
  repeat {
    batch <- qc_generate_batch(docs, theme, definition, model, good_codes = qc_good_codes(state),
                               bad_examples = state$bad, existing = state$accepted, round = round, ...)
    state <- qc_review(batch, state)
    again <- tolower(trimws(readline("\nAnother batch of 5? (y/n): ")))
    if (!again %in% c("y", "yes")) break
    round <- round + 1L
  }
  invisible(state)
}
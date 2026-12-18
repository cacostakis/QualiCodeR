# ---------------------------------------------------------------------------------------
# AI open coding: the working parts (no screen code here).
# Chunk the text, build the prompt, ask the model, and check every quote against the document.
# The model is asked through Ollama's own address (see qc_ask_ollama below), not through ellmer.
# ---------------------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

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

# The codes already in the theme, each listed ONCE with its example quotes underneath.
# `examples`: a table with the columns code and quote (your own coded quotes + AI quotes you accepted).
# Codes are matched ignoring capitals and extra spaces. If everything does not fit in `budget_chars`,
# every code first gets one quote, then a second, and so on, so the range of codes is kept.
# Returns list(text = the block for the prompt, note = what was left out, "" if nothing).
# There is NO fixed limit on the number of codes, quotes per code, or quote length. The only limit is
# `budget_chars`: how much text fits in the model's memory next to the instructions and the text to code.
qc_examples_block <- function(examples, budget_chars = 6000) {
  if (is.null(examples) || nrow(examples) == 0) return(list(text = "", note = ""))
  ex <- tibble::tibble(code = stringr::str_squish(as.character(examples$code)),
                       quote = stringr::str_squish(as.character(examples$quote))) |>
    dplyr::filter(!is.na(code), !is.na(quote), nzchar(code), nzchar(quote)) |>
    dplyr::mutate(key = tolower(code)) |>
    dplyr::distinct(key, quote, .keep_all = TRUE)
  if (nrow(ex) == 0) return(list(text = "", note = ""))
  keys_all <- names(sort(table(ex$key), decreasing = TRUE))          # codes with the most quotes first
  keys     <- keys_all                                                # every code is listed
  picked   <- stats::setNames(vector("list", length(keys)), keys)
  used     <- 0
  for (r in seq_len(max(table(ex$key)))) for (k in keys) {
    q <- ex$quote[ex$key == k]
    if (length(q) < r) next
    line <- paste0("  - \"", q[r], "\"")                                 # the whole quote, not shortened
    if (r > 1 && used + nchar(line) > budget_chars) next               # every code keeps at least one quote
    picked[[k]] <- c(picked[[k]], line); used <- used + nchar(line)
  }
  blocks <- vapply(keys, function(k) paste0("CODE: ", ex$code[ex$key == k][1], "\n", paste(picked[[k]], collapse = "\n")),
                   character(1))
  n_sent <- sum(lengths(picked))
  list(
    text = paste0(
      "\nCODES ALREADY IN THIS THEME, each with example quotes from the researcher's codebook.\n",
      "Read the quotes to understand what each code means. When a new idea means the same as one of these codes, use that code name exactly; ",
      "only when the idea is really different make a new code. Reusing a code is not a reason to code less: still give every passage that fits. ",
      "Do not give a quote below the same code again (a different code on the same text is fine when it carries a second idea).\n\n",
      paste(blocks, collapse = "\n\n"), "\n"),
    note = if (length(keys) < length(keys_all) || n_sent < nrow(ex))
      paste0("To fit the model's memory, the AI was shown all ", length(keys), " codes but only ",
             n_sent, " of ", nrow(ex), " example quotes.") else "")
}

# The quote + code pairs you rejected on the review cards, with your reason. No fixed limit on how many,
# and quotes are not shortened. If they do not all fit in `budget_chars`, the newest ones are kept.
# Returns list(text, note) like qc_examples_block().
qc_rejected_block <- function(bad_examples, budget_chars = 3000) {
  if (is.null(bad_examples) || nrow(bad_examples) == 0) return(list(text = "", note = ""))
  b <- bad_examples
  lines <- paste0("- Quote: \"", stringr::str_squish(b$quote), "\" coded as \"", b$code, "\" was rejected",
                  ifelse(!is.na(b$reason) & nzchar(b$reason), paste0(": ", b$reason), ""),
                  ifelse(!is.na(b$note) & nzchar(b$note), paste0(" (", b$note, ")"), ""))
  keep <- rev(cumsum(rev(nchar(lines))) <= budget_chars)                # count back from the newest
  keep[length(keep)] <- TRUE                                            # the newest is always sent
  list(text = paste0("\nNOT LIKE THIS (the researcher rejected these; do not repeat the mistake):\n",
                     paste(lines[keep], collapse = "\n"), "\n"),
       note = if (!all(keep)) paste0("To fit the model's memory, the AI was shown the newest ", sum(keep), " of ",
                                     length(keep), " rejected examples.") else "")
}

# Everything that goes in the instructions: the task, the codes with their quotes, the rejected examples.
# How much room the examples get depends on the model's memory (`num_ctx`, in tokens; 1 token is about 3.5 characters):
# up to about a third for codes with quotes, a tenth for rejected examples. The rest is for the text to code and the answer.
# Returns list(text = the instructions, note = what did not fit, "" if everything did).
qc_system_prompt <- function(theme, definition, examples = NULL, bad_examples = NULL, num_ctx = 8192, closed = NULL) {
  # `closed`: NULL for open coding; or a table of the allowed codes (code, definition) for closed coding (R/ai_closed.R)
  ex  <- if (is.null(closed)) qc_examples_block(examples, budget_chars = floor(0.35 * num_ctx * 3.5))
         else qc_closed_block(closed, examples, budget_chars = floor(0.35 * num_ctx * 3.5))
  bad <- qc_rejected_block(bad_examples, budget_chars = floor(0.10 * num_ctx * 3.5))
  list(text = if (is.null(closed)) qc_build_prompt(theme, definition, ex$text, bad$text)
             else qc_closed_prompt(theme, definition, ex$text, bad$text),
       note = trimws(paste(ex$note, bad$note)))
}

# `examples_text`: the block made by qc_examples_block(); `rejected_text`: the block made by qc_rejected_block().
qc_build_prompt <- function(theme, definition, examples_text = "", rejected_text = "") {
  good <- examples_text
  bad  <- rejected_text
  paste0(
"You are helping a researcher do open qualitative coding of interview or survey text. Codes must come from the text itself.

THEME: ", theme, "
THEME DEFINITION: ", definition, "

Task: from the numbered text chunks you are sent, find the passages that relate to this theme and its definition, and code each INDIVIDUAL IDEA in them. Every idea gets its own code and the quote that supports it.

Guidance (use judgement; these are preferences, not rigid rules):
- Look for individual ideas. A single sentence can hold more than one idea: when a sentence is rich and carries several clear ideas, give each idea its own code (the same quote, or overlapping quotes, once for each code). Do not skip an idea because the sentence already has a code.
- One code describes ONE idea. Prefer two simple codes over one code that mixes ideas.
- Work in this order for each idea: first copy the quote, then name the idea, then check the codes already listed below. If one of them already names the same idea, use that exact name instead of making a new one. Reusing a name never means giving fewer quotes: still code every passage that fits.
- Name codes with a very descriptive, concrete phrase that says what the quote shows and adds no meaning of its own. A phrase of a few words is often enough. Do not interpret, judge or generalise beyond the quote.
- Copy each quote EXACTLY, character for character, from its chunk. Never paraphrase or fix typos.
- A quote must be long enough to understand the ONE idea it is coded for. That is usually 1 to 2 sentences, and sometimes more. A quote is never longer than 600 characters (about 100 words): if the idea runs longer than that, choose the part that carries it best. If one sentence is vague on its own (for example \"I don't know\"), include the explanation around it. If the text has odd or missing punctuation, choose a self-contained passage.
- Only use passages that relate to the theme and its definition. If nothing in the chunks fits, still answer in the required JSON format, with an empty excerpts list.
", good, bad)
}

# ---- 4b. ASK OLLAMA ---------------------------------------------------
# The app talks to Ollama directly (its /api/chat address) instead of through ellmer, because ellmer's
# own documentation says its Ollama route is limited to 2048 tokens. Here we can ask for more memory
# ("num_ctx"), which is what makes room for example quotes and for reading a whole document at once.
# Source: Ollama API documentation (github.com/ollama/ollama, docs/api.md): "format" takes a JSON schema,
# "options" takes num_ctx and temperature; /api/show reports each model's own maximum ("context_length").
#
# The memory used = the model's own maximum, but not more than options(qcoder.num_ctx) (default 16384 tokens,
# roughly 12 pages), because very large memories need a lot of RAM and are slow on an ordinary computer.
qc_ctx_cache <- new.env()
qc_num_ctx <- function(model = NULL, base_url = "http://localhost:11434") {
  ceiling_ctx <- as.integer(getOption("qcoder.num_ctx", 16384L))
  if (is.null(model) || !is.null(getOption("qcoder.ask"))) return(min(8192L, ceiling_ctx))   # test mode: no Ollama
  key <- paste(base_url, model)
  if (is.null(qc_ctx_cache[[key]])) {
    own <- tryCatch({
      r <- httr2::request(paste0(base_url, "/api/show")) |>
        httr2::req_body_json(list(model = model)) |> httr2::req_timeout(10) |> httr2::req_perform()
      info <- httr2::resp_body_json(r)$model_info
      as.integer(info[[grep("context_length$", names(info))[1]]])
    }, error = function(e) NA_integer_)
    assign(key, if (length(own) == 1 && !is.na(own)) own else 8192L, envir = qc_ctx_cache)   # not reported: assume 8192
  }
  min(qc_ctx_cache[[key]], ceiling_ctx)
}

# ---- 4c. CUT DOCUMENTS FOR THE FULL RUN ---------------------------------
# One piece per document whenever the document fits in `piece_chars`. A longer document is cut at sentence
# line breaks into the largest pieces that fit, and each piece after the first starts a little EARLIER
# (at least `overlap_chars` = 600, the longest quote the AI is told to make), so a quote that sits on a
# cut is always seen whole in the next piece. `fresh_from` marks where the
# not-yet-read text of a piece begins: a quote lying completely before it was already read with the
# previous piece, so it is not coded a second time. Two documents are never put in one piece.
qc_split_docs <- function(docs, piece_chars, overlap_chars = 600) {
  out <- purrr::map(seq_len(nrow(docs)), function(i) {
    txt <- docs$qcoder_text[i]
    if (is.na(txt) || !nzchar(trimws(txt))) return(NULL)
    len <- stringr::str_length(txt)
    if (len <= piece_chars) {
      cuts <- list(c(1, len))
    } else {
      cuts <- qc_chunk_one(txt, max(500, piece_chars - overlap_chars - 300))   # 300: room for the overlap to end on a whole line
    }
    line_starts <- c(1, stringr::str_locate_all(txt, "\n")[[1]][, "end"] + 1)
    fresh <- vapply(cuts, `[`, numeric(1), 1)
    start <- vapply(seq_along(cuts), function(k) {
      if (k == 1) return(fresh[k])
      cand <- line_starts[line_starts <= fresh[k] - overlap_chars]      # go back AT LEAST overlap_chars, to a line start
      if (length(cand) > 0) max(cand) else 1
    }, numeric(1))
    tibble::tibble(qcoder_file_name = docs$qcoder_file_name[i], start = start,
                   end = vapply(cuts, `[`, numeric(1), 2), fresh_from = fresh) |>
      dplyr::mutate(text = stringr::str_sub(txt, start, end))
  })
  dplyr::bind_rows(out)
}

# How long a piece of text may be (in characters), given the instructions already written and the model's memory.
# Room is kept for the answer too: the model copies quotes out of the text, so the answer can be about half as long as the text.
# A piece is also never longer than options(qcoder.piece_chars) (default 4000 characters, about 1 page): a slow local model
# answers a short piece in a few minutes, so one request never runs for ages and little is lost if one fails or the computer
# sleeps. The instructions and example quotes are the same in every request, so Ollama does not have to re-read them each time.
qc_piece_chars <- function(system_chars, num_ctx) {
  tokens_for_text <- (num_ctx - 400 - system_chars / 3.5) / 1.5
  min(max(2000, floor(tokens_for_text * 3.5)), as.integer(getOption("qcoder.piece_chars", 4000L)))
}

qc_answer_schema <- function() list(
  type = "object", required = list("excerpts"),
  properties = list(excerpts = list(
    type = "array",
    items = list(
      type = "object", required = list("chunk", "quote", "code"),
      properties = list(                       # the order matters: the model writes the quote first, then names it
        chunk = list(type = "integer", description = "Number of the chunk the quote comes from"),
        quote = list(type = "string",  description = "Exact verbatim text copied from that chunk"),
        code  = list(type = "string",  description = "Descriptive, concrete code name for the one idea in the quote (an existing code name when the same idea is already coded)"))))))

# Read the model's JSON answer. If it was cut off in the middle (the model ran out of room to write), keep everything
# up to the last complete item instead of losing the whole answer.
qc_parse_answer <- function(txt) {
  ans <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.null(ans)) return(ans)
  ends <- rev(as.integer(gregexpr("}", txt, fixed = TRUE)[[1]])); ends <- ends[ends > 0]
  for (p in utils::head(ends, 300)) for (closer in c("]}", "}", "]}}")) {
    ans <- tryCatch(jsonlite::fromJSON(paste0(substr(txt, 1, p), closer), simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(ans)) { attr(ans, "cut") <- TRUE; return(ans) }
  }
  stop("the answer was not valid JSON", call. = FALSE)
}

qc_ask_ollama <- function(system, user, model, base_url = "http://localhost:11434", num_ctx = qc_num_ctx(model, base_url),
                          schema = qc_answer_schema()) {       # the shape the answer must have
  resp <- httr2::request(paste0(base_url, "/api/chat")) |>
    httr2::req_body_json(list(
      model = model, stream = FALSE, format = schema,
      # num_predict: the most the model may WRITE. It stops a model that loops (writing the same quote again and again)
      # from running until the wait limit; the complete quotes written before the stop are kept (see qc_parse_answer).
      options  = list(temperature = 0.3, num_ctx = num_ctx, num_predict = as.integer(getOption("qcoder.max_output_tokens", 4096L))),
      messages = list(list(role = "system", content = system), list(role = "user", content = user)))) |>
    httr2::req_timeout(getOption("qcoder.timeout", 900)) |>   # seconds to wait for an answer (a full run halves a request that times out)
    httr2::req_error(body = function(r) tryCatch(httr2::resp_body_json(r)$error, error = function(e) NULL)) |>
    httr2::req_perform()
  out <- httr2::resp_body_json(resp)
  ans <- qc_parse_answer(out$message$content)
  if (isTRUE(attr(ans, "cut")))
    message("The model's answer was cut off at its length limit. The complete quotes before the cut were kept.")
  attr(ans, "tokens_in") <- out$prompt_eval_count          # how many tokens of the prompt the model really read
  ans
}

# ---- 5. ASK THE MODEL FOR ONE BATCH ---------------------------------
# `examples`: a table with code and quote (the codes already in the theme, with their quotes), shown to the model
# `existing`: a table with qcoder_file_name, char_start, char_end, code (quotes already coded for the theme);
#             a proposal that repeats one of these is discarded
# `ask`: leave NULL to use Ollama. (For testing, pass a function(system, user) that returns a fake answer.)
qc_generate_batch <- function(docs, theme, definition, model, n = 5,
                              examples = NULL, bad_examples = NULL, existing = NULL,
                              round = 1L, chunk_chars = 900, n_chunks = 3, ask = NULL,
                              base_url = "http://localhost:11434", num_ctx = qc_num_ctx(model, base_url),
                              chunks = NULL, request = NULL, prompt = NULL, closed = NULL) {
  # `closed`: leave NULL for open coding; or the codes the AI may use (code, definition), see R/ai_closed.R
  # `prompt`: leave NULL to write the instructions here; or hand in the result of qc_system_prompt() (the full run
  #           writes them once and reuses them for every request)
  # `n`: only used in the request line ("Propose n quotes"). Every quote the model returns is checked; none is cut off.
  # `chunks`: leave NULL to pick n_chunks chunks at random; or hand in rows of qc_chunk_docs() to read exactly those
  # `request`: the first line of the message to the model; leave NULL for "Propose n quotes with codes ..."
  if (is.null(ask)) ask <- getOption("qcoder.ask")                # test hook: options(qcoder.ask = function(system, user) ...)
  if (is.null(ask)) ask <- function(system, user) qc_ask_ollama(system, user, model, base_url, num_ctx,
    schema = if (is.null(closed)) qc_answer_schema() else qc_answer_schema_closed(closed$code))
  if (is.null(chunks)) {                                  # training: a few passages picked at random
    all_chunks <- qc_chunk_docs(docs, chunk_chars)
    if (nrow(all_chunks) == 0) stop("No text found in the documents.")
    sel <- all_chunks[sample(nrow(all_chunks), min(n_chunks, nrow(all_chunks))), ]
  } else sel <- chunks                                    # full text: exactly the passages that were handed in
  sel$chunk_no <- seq_len(nrow(sel))

  # when a chunk is the answer to a marked interview question, the model is told the question (context only)
  ctx_line <- if ("context" %in% names(sel))
    ifelse(!is.na(sel$context) & nzchar(sel$context),
           paste0("(This text is the answer to the interview question: \"", sel$context,
                  "\". The question is context only: never quote it.)\n"), "") else ""
  blk    <- if (is.null(prompt)) qc_system_prompt(theme, definition, examples, bad_examples, num_ctx, closed) else prompt
  system <- blk$text
  user   <- paste0(if (is.null(request)) paste0("Propose ", n, " quotes with codes, spread over the chunks. Code individual ideas: a rich sentence can carry more than one. Give fewer only if the chunks really hold fewer ideas that fit the theme.") else request,
                   "\n\nTEXT CHUNKS\n\n",
                   paste0("[CHUNK ", sel$chunk_no, "]\n", ctx_line, sel$text, collapse = "\n\n"))
  tokens <- ceiling((nchar(system) + nchar(user)) / 3.5)  # rough guess: about 3.5 characters per token
  if (tokens > num_ctx - 300)
    message("Heads up: the prompt is about ", tokens, " tokens and the model's memory is set to ", num_ctx,
            ", so the model may lose the start of its instructions.")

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
  kept <- list(); dropped <- list(); n_reread <- 0L
  drop <- function(i, why) dropped[[length(dropped) + 1]] <<-
    tibble::tibble(chunk = props$chunk[i], code = props$code[i], quote = props$quote[i], reason = why)

  for (i in seq_len(nrow(props))) {
    code <- trimws(as.character(props$code[i]))
    ch   <- sel[sel$chunk_no == props$chunk[i], ]
    if (is.na(code) || !nzchar(code)) { drop(i, "no code name"); next }
    if (is.null(closed) && !is.null(examples) && nrow(examples) > 0) {   # open coding: a name that is already in the theme is written as it is there
      known <- qc_closed_match(code, unique(examples$code))
      if (!is.na(known)) code <- known
    }
    if (!is.null(closed)) {                                   # closed coding: only the allowed codes, spelled as in the codebook
      canon <- qc_closed_match(code, closed$code)
      if (is.na(canon)) { drop(i, "code is not one of the allowed codes"); next }
      code <- canon
    }
    if (nrow(ch) != 1)                { drop(i, "unknown chunk number"); next }
    used <- have$char_start[have$qcoder_file_name == ch$qcoder_file_name & have$code == code] - ch$start + 1
    loc  <- qc_locate_quote(ch$text, props$quote[i], used)
    if (!loc$match %in% c("exact", "whitespace")) {
      drop(i, if (loc$match == "ambiguous") "quote matches several places" else "quote not found in the text"); next
    }
    s <- ch$start + loc$start - 1; e <- ch$start + loc$end - 1
    if ("fresh_from" %in% names(ch) && e < ch$fresh_from) {    # this text was already read with the previous piece:
      n_reread <- n_reread + 1L; next                      # not coded a second time (and not reported as a discard)
    }
    same_doc <- have$qcoder_file_name == ch$qcoder_file_name
    # The same text MAY carry two different codes (same quote or overlapping quotes). Only a repeat of the
    # SAME code on the same or overlapping text is discarded, as in hand coding.
    if (any(same_doc & tolower(trimws(have$code)) == tolower(code) & have$char_start <= e & have$char_end >= s)) {
      drop(i, "this text already has this code"); next
    }
    row <- tibble::tibble(
      segment_id = NA_integer_, qcoder_file_name = ch$qcoder_file_name,
      char_start = as.integer(s), char_end = as.integer(e),
      quote = stringr::str_sub(ch$text, loc$start, loc$end),   # the document's own text, not the model's version
      code = code, comment = "", created = as.character(Sys.time()),
      coder = paste0("AI: ", model), status = "proposed", round = as.integer(round),
      match = loc$match, n_matches = loc$n_matches)
    kept[[length(kept) + 1]] <- row
    have <- dplyr::bind_rows(have, dplyr::select(row, qcoder_file_name, char_start, char_end, code))
  }
  proposed <- dplyr::bind_rows(kept)
  dropped  <- dplyr::bind_rows(dropped)
  res <- list(proposed = proposed, dropped = dropped, n_asked = nrow(props) - n_reread,
              system_prompt = system, user_prompt = user, tokens_est = tokens,
              tokens_in = attr(raw, "tokens_in"), num_ctx = num_ctx, examples_note = blk$note)
  message(qc_summarise_batch(res))
  res
}

# "5 proposed by the model, 4 kept, 1 discarded (quote not found in the text: 1)."
qc_summarise_batch <- function(res) {
  d <- res$dropped
  n_drop <- if (is.null(d)) 0L else nrow(d)
  extra  <- res$n_asked - nrow(res$proposed) - n_drop      # the model sent more than was asked for
  paste0(res$n_asked, " proposed by the model, ", nrow(res$proposed), " kept",
         if (n_drop > 0) paste0(", ", n_drop, " discarded (",
           paste(names(table(d$reason)), table(d$reason), sep = ": ", collapse = "; "), ")") else "",
         if (extra > 0) paste0(", ", extra, " not looked at (more than you asked for)") else "", ".")
}

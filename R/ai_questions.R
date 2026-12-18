# ---------------------------------------------------------------------------------------
# AI QUESTION IDENTIFICATION ("Find interview questions").
# For each document that uses a questionnaire, the AI reads the numbered questions and the document and
# suggests where the interviewer FIRST asks each question: up to 3 places per question. You see each
# suggestion as a card and accept or reject it. Accepting one marks that question in the document, exactly
# as marking it by hand on the Code text page does, and drops the other suggestions for that question.
#
# Rules (agreed with the project owner):
#   - questions already marked in a document are left alone
#   - a question that was not asked gets no suggestion ("no match found")
#   - no learning from earlier documents: every document is read fresh
#   - the speaker label in front of a question ("Interviewer:") is part of the marked text
#   - a suggestion is only kept if its text is found word for word in the document
#
# Where things are kept (in store$questions, saved with the project):
#   candidates  the suggestions waiting for you: document, questionnaire, question, position, rank, quote
#   searched    which document + question the AI has already looked for, and how many places it found
# ---------------------------------------------------------------------------------------

# The standard guidance. You can edit it on the page before a run; this is only the starting text.
qf_default_guidance <- function() paste(
  "You are finding where an interviewer asks each question of an interview questionnaire.",
  "The interviewer often words a question differently from the script, splits it up, or adds a lead-in.",
  "For each question, find where it is FIRST asked.",
  "Quote the interviewer's whole question exactly as it appears in the text, including the speaker label in front of it if there is one.",
  "Give the 3 best candidate places for each question that was asked, as 3 separate matches with rank 1, 2 and 3.",
  "Rank 1 is the place most likely to be the FIRST time the question is asked; rank 2 and 3 are the next best alternatives, so the researcher can compare them.",
  "The 3 places must be different interviewer turns in different parts of the text.",
  "Give fewer than 3 only if the text has fewer interviewer turns that could plausibly be that question.",
  "If a question was never asked at all, return nothing for it.",
  sep = "\n")

# Everything the model is told before it sees the text: your guidance, the speaker label, the questions.
qf_prompt <- function(guidance, label, questions) {
  paste0(
    trimws(guidance), "\n",
    if (nzchar(trimws(label))) paste0("\nIn this text the interviewer's lines start with: ", trimws(label), "\n") else "",
    "\nQUESTIONS (number, then the wording in the questionnaire)\n",
    paste0("Q", questions$q_no, ". ", questions$question, collapse = "\n"),
    "\n\nAnswer in the required JSON format: a list of matches, up to 3 per question. Each match has the question number, a rank ",
    "(1 = most likely the first time it is asked, then 2, then 3), and the quote copied EXACTLY, character for character, from the text. ",
    "Never paraphrase.\n")
}

qf_schema <- function() list(
  type = "object", required = list("matches"),
  properties = list(matches = list(
    type = "array",
    items = list(
      type = "object", required = list("question", "rank", "quote"),
      properties = list(
        question = list(type = "integer", description = "Number of the questionnaire question"),
        rank     = list(type = "integer", description = "1 for the most likely place, then 2, then 3"),
        quote    = list(type = "string",  description = "The interviewer's question, copied exactly from the text"))))))

# Look for the questions in ONE document. `questions`: a table with q_no and question (only the ones to look for).
# Returns list(cands = a table with q_no, rank, char_start, char_end; failed = TRUE if the model gave no usable answer;
#              error = the model's message if it failed).
# Test hook: options(qcoder.ask_questions = function(system, user) ...) answers instead of Ollama.
qf_find_in_doc <- function(doc_name, doc_text, questions, guidance, label = "", model,
                           base_url = "http://localhost:11434", num_ctx = qc_num_ctx(model, base_url), ask = NULL) {
  if (is.null(ask)) ask <- getOption("qcoder.ask_questions")
  if (is.null(ask)) ask <- function(system, user) qc_ask_ollama(system, user, model, base_url, num_ctx, schema = qf_schema())
  system <- qf_prompt(guidance, label, questions)
  # a document goes to the model whole when it fits; a longer one in overlapping pieces (as in the full coding run)
  pieces <- qc_split_docs(tibble::tibble(qcoder_file_name = doc_name, qcoder_text = doc_text),
                          qc_piece_chars(nchar(system), num_ctx))
  found <- list(); failed <- FALSE; error <- ""
  for (k in seq_len(nrow(pieces))) {
    raw <- tryCatch(ask(system, paste0("INTERVIEW TEXT\n\n", pieces$text[k])),
                    error = function(e) { failed <<- TRUE; error <<- conditionMessage(e); NULL })
    if (is.null(raw)) next
    for (m in raw$matches %||% list()) {
      q <- suppressWarnings(as.integer(m$question %||% NA))
      if (is.na(q) || !q %in% questions$q_no) next                       # not one of the questions asked for
      loc <- qc_locate_quote(pieces$text[k], as.character(m$quote %||% ""))
      if (!loc$match %in% c("exact", "whitespace")) next                 # not found word for word: not kept
      s <- pieces$start[k] + loc$start - 1; e <- pieces$start[k] + loc$end - 1
      s <- qf_include_speaker(doc_text, s, label)
      found[[length(found) + 1]] <- tibble::tibble(q_no = q, rank = suppressWarnings(as.integer(m$rank %||% 9L)),
                                                   char_start = as.integer(s), char_end = as.integer(e))
    }
  }
  cands <- dplyr::bind_rows(found)
  if (nrow(cands) > 0) {
    cands$rank[is.na(cands$rank)] <- 9L
    cands <- cands |>
      dplyr::arrange(q_no, rank, char_start) |>
      dplyr::distinct(q_no, char_start, char_end, .keep_all = TRUE) |>
      dplyr::group_by(q_no) |> dplyr::slice_head(n = 3) |>             # at most 3 places per question
      dplyr::mutate(rank = dplyr::row_number()) |> dplyr::ungroup()
  } else cands <- tibble::tibble(q_no = integer(), rank = integer(), char_start = integer(), char_end = integer())
  list(cands = cands, failed = failed, error = error)
}

# The speaker label in front of a question belongs to the marked text. If the model quoted the question
# without it, move the start back to the beginning of the line when that line starts with a speaker label
# (the one you typed, or anything short ending in a colon, like "Interviewer:" or "Q:").
qf_include_speaker <- function(doc_text, start, label = "") {
  before     <- stringr::str_sub(doc_text, 1, start - 1)
  line_start <- max(c(0L, stringr::str_locate_all(before, "\n")[[1]][, "end"])) + 1L
  prefix     <- trimws(stringr::str_sub(doc_text, line_start, start - 1))
  if (!nzchar(prefix)) return(start)
  # The line starts with a speaker label (and perhaps a lead-in such as "That sounds busy." before the question):
  # the mark begins at the start of that line, so the label and the lead-in do not end up in the previous answer.
  typed   <- nzchar(trimws(label)) && startsWith(tolower(prefix), tolower(trimws(label)))
  generic <- stringr::str_detect(prefix, "^[\\p{L}0-9 ._-]{1,25}:")
  if (typed || generic) line_start else start
}

# ============================== the page ==============================
qf_ui <- function() {
  tagList(
    p(class = "text-muted",
      "The AI reads each document that uses the chosen questionnaire and suggests where the interviewer first asks each ",
      "question. You accept or reject each suggestion. Accepting one marks the question in the document, the same as ",
      "marking it yourself on the Code text page."),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Setup"),
        selectInput("qf_script", "Questionnaire", choices = c("Choose a questionnaire..." = "")),
        uiOutput("qf_script_note"),
        textInput("qf_label", "How the interviewer is labelled in the text (optional)", width = "100%",
                  placeholder = "For example:  Interviewer:   or   I:"),
        textAreaInput("qf_guidance", "Guidance for the AI (you can edit this)", value = qf_default_guidance(), rows = 9, width = "100%"),
        actionLink("qf_guidance_reset", "Put the standard guidance back")
      ),
      card(
        card_header("Run"),
        uiOutput("qf_run_note"),
        div(class = "d-flex gap-2 flex-wrap",
            shinyjs::disabled(actionButton("qf_run", "Find the questions", icon = icon("magnifying-glass"), class = "btn-primary")),
            shinyjs::hidden(actionButton("qf_cancel", "Cancel (keeps what was found)", icon = icon("stop"), class = "btn-outline-danger"))),
        uiOutput("qf_last")
      )
    ),
    uiOutput("qf_cards")
  )
}

qf_server <- function(input, output, session, store, h) {

  nz <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)

  observe({                                           # the questionnaire choices follow the project
    sc <- store$questions$scripts; keep <- isolate(input$qf_script)
    ch <- c("Choose a questionnaire..." = "", stats::setNames(as.character(sc$script_id), sc$script))
    updateSelectInput(session, "qf_script", choices = ch, selected = if (nz(keep) && keep %in% ch) keep else "")
  })
  observeEvent(input$qf_guidance_reset, updateTextAreaInput(session, "qf_guidance", value = qf_default_guidance()))

  script_id <- reactive(if (nz(input$qf_script)) as.integer(input$qf_script) else NULL)

  # For the chosen questionnaire: every document + question pair, and where it stands
  #   marked   = already marked in the document (by you or by accepting a suggestion)
  #   waiting  = the AI has suggestions waiting for your decision
  #   searched = the AI has looked for it
  status <- reactive({
    id <- script_id(); if (is.null(id)) return(NULL)
    q    <- store$questions
    docs <- intersect(q$doc_scripts$qcoder_file_name[q$doc_scripts$script_id == id], store$files$qcoder_file_name)
    sq   <- q$script_questions[q$script_questions$script_id == id, ]
    sq   <- sq[order(sq$q_no), ]
    if (length(docs) == 0 || nrow(sq) == 0) return(list(docs = docs, questions = sq, grid = NULL))
    grid <- tidyr_free_grid(docs, sq$q_no)
    key  <- function(f, n) paste(f, n, sep = "\r")
    grid$marked   <- key(grid$doc, grid$q_no) %in% key(q$marks$qcoder_file_name, q$marks$q_no)
    grid$waiting  <- key(grid$doc, grid$q_no) %in% key(q$candidates$qcoder_file_name[q$candidates$script_id == id],
                                                       q$candidates$q_no[q$candidates$script_id == id])
    grid$searched <- key(grid$doc, grid$q_no) %in% key(q$searched$qcoder_file_name[q$searched$script_id == id],
                                                       q$searched$q_no[q$searched$script_id == id])
    grid$todo     <- !grid$marked & !grid$searched    # the AI still has to look for these
    list(docs = docs, questions = sq, grid = grid)
  })
  tidyr_free_grid <- function(docs, q_nos) tibble::tibble(doc = rep(docs, each = length(q_nos)), q_no = rep(q_nos, times = length(docs)))

  output$qf_script_note <- renderUI({
    st <- status(); if (is.null(st)) return(NULL)
    if (length(st$docs) == 0) return(div(class = "alert alert-warning py-2 small",
      "No documents use this questionnaire yet. Go to the Upload page (first icon on the left), click Edit on the ",
      "questionnaire, choose its documents and save."))
    g <- st$grid
    p(class = "small text-muted", paste0(
      nrow(st$questions), " question(s), ", length(st$docs), " document(s). Marked so far: ", sum(g$marked), " of ", nrow(g),
      ". Suggestions waiting for you: ", sum(g$waiting & !g$marked), "."))
  })

  ollama_ok <- reactive(h$fake_questions() || nz(input$ai_model))
  job <- reactiveValues(active = FALSE)
  st  <- new.env()
  last <- reactiveVal(NULL)

  run_state <- reactive({                             # "" when a run can start, otherwise why not
    s <- status()
    if (!ollama_ok())                 "Choose a model above first."
    else if (is.null(s))              "Choose a questionnaire."
    else if (length(s$docs) == 0)     "Attach documents to this questionnaire first (Upload page)."
    else if (!any(s$grid$todo))       "Nothing left to look for: every question is marked or has already been searched."
    else ""
  })
  observe(shinyjs::toggleState("qf_run", condition = !nzchar(run_state()) && !job$active))

  output$qf_run_note <- renderUI({
    if (job$active) return(p(class = "small", "The AI is reading the documents. See the progress box in the corner."))
    s <- status()
    tagList(
      if (h$fake_questions()) p(class = "small mb-1", style = "color: var(--qcoder-warn);",
        "Test mode: a fake model is answering, not Ollama (options(qcoder.ask_questions) is set)."),
      if (nzchar(run_state())) p(class = "small text-muted", em(run_state()))
      else p(class = "small", paste0(
        "The AI will read ", length(unique(s$grid$doc[s$grid$todo])), " document(s) and look for ", sum(s$grid$todo),
        " question(s) that are not marked yet. One request to the model per document.")),
      if (!is.null(s) && !is.null(s$grid) && any(s$grid$searched & !s$grid$marked & !s$grid$waiting))
        p(class = "small", actionLink("qf_again", paste0(
          "Look again for the ", sum(s$grid$searched & !s$grid$marked & !s$grid$waiting),
          " question(s) that were searched but have no suggestion left"))))
  })
  output$qf_last <- renderUI(if (!is.null(last())) div(class = "alert alert-info py-2 small mt-3", last()))

  observeEvent(input$qf_again, {                      # forget that these were searched, so the next run looks again
    id <- script_id(); s <- status(); req(id, s$grid)
    g <- s$grid[s$grid$searched & !s$grid$marked & !s$grid$waiting, ]
    all <- store$questions
    drop <- all$searched$script_id == id & paste(all$searched$qcoder_file_name, all$searched$q_no) %in% paste(g$doc, g$q_no)
    all$searched <- all$searched[!drop, ]
    store$questions <- all
  })

  # ---- the run: one document per turn, so progress and Cancel stay alive; results are saved as they arrive ----
  observeEvent(input$qf_run, {
    if (nzchar(run_state()) || job$active) return()
    s <- status()
    st$id       <- script_id()
    st$model    <- if (h$fake_questions()) "test (fake model)" else input$ai_model
    st$ctx      <- qc_num_ctx(if (h$fake_questions()) NULL else st$model)
    st$guidance <- input$qf_guidance; st$label <- if (is.null(input$qf_label)) "" else input$qf_label
    st$todo     <- s$grid[s$grid$todo, ]
    st$docs     <- unique(st$todo$doc)
    st$questions <- s$questions
    st$i <- 0L; st$warm <- FALSE; st$n_found <- 0L; st$n_none <- 0L; st$failed <- character(); st$started <- Sys.time()
    st$progress <- shiny::Progress$new(session, min = 0, max = length(st$docs))
    st$progress$set(value = 0, message = "Finding interview questions", detail = paste0("Document 1 of ", length(st$docs), " is with the model..."))
    shinyjs::show("qf_cancel")
    job$active <- TRUE
  })

  stop_run <- function(how) {
    if (!is.null(st$progress)) { st$progress$close(); st$progress <- NULL }
    shinyjs::hide("qf_cancel"); job$active <- FALSE
    mins <- round(as.numeric(difftime(Sys.time(), st$started, units = "mins")), 1)
    last(paste0("Run ", how, " after ", mins, " min: ", st$i, " of ", length(st$docs), " document(s) read. Suggestions for ",
                st$n_found, " question(s); no match found for ", st$n_none, ".",
                if (length(st$failed) > 0) paste0(" The model gave no usable answer for: ", paste(st$failed, collapse = ", "),
                                                  ". Click 'Find the questions' again to retry these.") else ""))
  }
  observeEvent(input$qf_cancel, { if (job$active) { stop_run("cancelled"); showNotification("Cancelled. What was found is kept.", duration = 5) } })

  observe({
    req(job$active)
    if (isTRUE(isolate(one_document()))) invalidateLater(200)
  })

  one_document <- function() {                        # returns TRUE while there is more to do
    if (!st$warm) { st$warm <- TRUE; return(TRUE) }
    st$i <- st$i + 1L
    doc  <- st$docs[st$i]
    qs   <- st$questions[st$questions$q_no %in% st$todo$q_no[st$todo$doc == doc], ]
    txt  <- store$files$qcoder_text[store$files$qcoder_file_name == doc][1]
    res  <- tryCatch(qf_find_in_doc(doc, txt, qs, st$guidance, st$label, st$model, num_ctx = st$ctx),
                     error = function(e) list(cands = NULL, failed = TRUE, error = conditionMessage(e)))
    if (isTRUE(res$failed) || is.null(res$cands)) {
      st$failed <- c(st$failed, doc)                  # not recorded as searched, so the next run tries again
    } else {
      all <- store$questions; now <- as.character(Sys.time()); c0 <- res$cands
      if (nrow(c0) > 0) all$candidates <- dplyr::bind_rows(all$candidates, tibble::tibble(
        cand_id = max(c(0L, all$candidates$cand_id)) + seq_len(nrow(c0)), qcoder_file_name = doc, script_id = st$id,
        q_no = c0$q_no, char_start = c0$char_start, char_end = c0$char_end,
        quote = stringr::str_sub(txt, c0$char_start, c0$char_end), rank = c0$rank, model = st$model, created = now))
      all$searched <- dplyr::bind_rows(all$searched, tibble::tibble(
        qcoder_file_name = doc, script_id = st$id, q_no = qs$q_no,
        n_found = vapply(qs$q_no, function(n) sum(c0$q_no == n), integer(1)), created = now))
      store$questions <- all
      st$n_found <- st$n_found + length(unique(c0$q_no)); st$n_none <- st$n_none + sum(!qs$q_no %in% c0$q_no)
    }
    if (st$i >= length(st$docs)) { stop_run("finished"); showNotification("Finished looking for the questions.", duration = 6); qc_chime(session, input); return(FALSE) }
    st$progress$set(value = st$i, detail = paste0("Document ", st$i + 1L, " of ", length(st$docs), " is with the model. ",
                                                  st$n_found, " question(s) with suggestions so far."))
    TRUE
  }

  # ---- the suggestions, as cards ----
  # The suggestion highlighted inside its surrounding text. Enough text on both sides to judge it: what was said
  # before, and what follows (which is what would become the answer to the question if you accept it).
  ctx_html <- function(txt, start, end, n_words = 70) {
    esc <- htmltools::htmlEscape
    ctx <- context_parts(txt, start, end, n_words = n_words)
    p(class = "mt-1 mb-2", style = "white-space: pre-wrap; line-height: 1.7;", HTML(paste0(
      "<span style='opacity: 0.8;'>", if (ctx$cut_before) "… " else "", esc(ctx$before), "</span>",
      "<mark style='background-color: rgba(var(--qcoder-q-rgb), 0.45); color: inherit; padding: 1px 2px; border-radius: 3px; font-weight: 600;'>",
      esc(ctx$quote), "</mark>",
      "<span style='opacity: 0.8;'>", esc(ctx$after), if (ctx$cut_after) " …" else "", "</span>")))
  }
  card_btn <- function(label, act, id, class) tags$button(
    type = "button", class = paste("btn btn-sm", class),
    onclick = sprintf("Shiny.setInputValue('qf_card', {id: %d, act: '%s'}, {priority: 'event'})", id, act), label)

  output$qf_cards <- renderUI({
    id <- script_id(); s <- status()
    if (is.null(id) || is.null(s) || is.null(s$grid)) return(NULL)
    q     <- store$questions
    cands <- q$candidates[q$candidates$script_id == id & q$candidates$qcoder_file_name %in% s$docs, ]
    none  <- s$grid[s$grid$searched & !s$grid$marked & !s$grid$waiting, ]
    if (nrow(cands) == 0 && nrow(none) == 0) return(NULL)
    wording <- function(n) s$questions$question[match(n, s$questions$q_no)]
    card(
      class = "mt-3",
      card_header("Review the suggestions"),
      p(class = "small text-muted", "For each question the places are listed in the order they appear in the document. ",
        "Accept the place where the question is first asked; the other suggestions for that question are then dropped."),
      lapply(intersect(s$docs, unique(c(cands$qcoder_file_name, none$doc))), function(doc) {
        txt <- store$files$qcoder_text[store$files$qcoder_file_name == doc][1]
        dc  <- cands[cands$qcoder_file_name == doc, ]
        tagList(
          h6(class = "mt-3", icon("file-lines"), " ", doc),
          lapply(sort(unique(dc$q_no)), function(n) {
            qc <- dc[dc$q_no == n, ]; qc <- qc[order(qc$char_start), ]          # in document order
            div(class = "border rounded p-2 mb-2",
              div(tags$strong(style = "color: var(--qcoder-q);", paste0("Q", n, ". ")), wording(n)),
              lapply(seq_len(nrow(qc)), function(i) div(
                class = "border-top mt-2 pt-2",
                div(class = "small text-muted", paste0("Place ", i, " of ", nrow(qc), " in the document, about ",
                                                       round(100 * qc$char_start[i] / max(1L, nchar(txt))), "% of the way through"),
                    if (qc$rank[i] == 1 && nrow(qc) > 1) tags$span(class = "badge bg-primary ms-2", "AI's best guess")),
                ctx_html(txt, qc$char_start[i], qc$char_end[i]),
                # (space kept here for controls to move the start and end of the selected text; not built yet)
                div(class = "qc-adjust-slot"),
                div(class = "d-flex gap-2",
                    card_btn("Accept", "accept", qc$cand_id[i], "btn-primary"),
                    card_btn("Reject", "reject", qc$cand_id[i], "btn-outline-danger")))))
          }),
          if (any(none$doc == doc)) p(class = "small text-muted mb-1", paste0(
            "No match found for: ", paste0("Q", sort(none$q_no[none$doc == doc]), collapse = ", "),
            ". If it was asked, mark it by hand on the Code text page.")))
      })
    )
  })

  observeEvent(input$qf_card, {
    a   <- input$qf_card; all <- store$questions
    row <- all$candidates[all$candidates$cand_id == a$id, ]
    if (nrow(row) != 1) return()
    same <- all$candidates$qcoder_file_name == row$qcoder_file_name & all$candidates$script_id == row$script_id &
            all$candidates$q_no == row$q_no
    if (a$act == "accept") {
      already <- any(all$marks$qcoder_file_name == row$qcoder_file_name & all$marks$q_no == row$q_no)
      if (!already) all$marks <- dplyr::bind_rows(all$marks, tibble::tibble(
        qcoder_file_name = row$qcoder_file_name, script_id = row$script_id, q_no = row$q_no,
        char_start = row$char_start, char_end = row$char_end, created = as.character(Sys.time())))
      all$candidates <- all$candidates[!same, ]                           # the other places for this question are dropped
      showNotification(paste0("Q", row$q_no, " marked in ", row$qcoder_file_name, "."), duration = 3)
    } else {
      all$candidates <- all$candidates[all$candidates$cand_id != a$id, ]
    }
    store$questions <- all
  })
}

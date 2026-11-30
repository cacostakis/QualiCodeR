# ---------------------------------------------------------------------------------------
# INTERVIEW QUESTIONNAIRES (piece 1 of the questions feature).
# A questionnaire is a named list of questions ("Teacher interview": Q1, Q2, ...). You type or paste
# the questions, they are numbered in the order given, and you say which documents use it.
#
# Everything is kept in ONE place in the project, store$questions, a list of four small tables:
#   scripts          one row per questionnaire:            script_id, script (its name), created
#   script_questions one row per question:                 script_id, q_no (1, 2, 3 ...), question (the wording)
#   doc_scripts      which questionnaire a document uses:  qcoder_file_name, script_id   (one per document)
#   marks            where a question sits in a document:  qcoder_file_name, script_id, q_no, char_start, char_end, created
#                    (not used yet: filled when questions are marked on the Code text page, the next piece)
# The document table and the code table are not touched.
# ---------------------------------------------------------------------------------------

empty_questions <- function() list(
  scripts          = tibble::tibble(script_id = integer(), script = character(), created = character()),
  script_questions = tibble::tibble(script_id = integer(), q_no = integer(), question = character()),
  doc_scripts      = tibble::tibble(qcoder_file_name = character(), script_id = integer()),
  marks            = tibble::tibble(qcoder_file_name = character(), script_id = integer(), q_no = integer(),
                                    char_start = integer(), char_end = integer(), created = character()),
  # AI question identification (R/ai_questions.R): suggestions waiting for you, and what was already searched
  candidates       = tibble::tibble(cand_id = integer(), qcoder_file_name = character(), script_id = integer(), q_no = integer(),
                                    char_start = integer(), char_end = integer(), quote = character(), rank = integer(),
                                    model = character(), created = character()),
  searched         = tibble::tibble(qcoder_file_name = character(), script_id = integer(), q_no = integer(),
                                    n_found = integer(), created = character()))

# A project saved before some of these tables existed: add the missing ones, empty.
qs_fill <- function(questions) {
  if (is.null(questions)) return(empty_questions())
  blank <- empty_questions()
  for (nm in setdiff(names(blank), names(questions))) questions[[nm]] <- blank[[nm]]
  questions
}

# Turn pasted text into a clean list of questions: one per line, empty lines dropped.
# A number typed in front ("1.", "2)", "Q3:", "4 -") is removed, because the app numbers the questions itself.
# A question that merely starts with a number ("3 things you like about teaching?") is left alone.
qs_parse <- function(text) {
  lines <- stringr::str_squish(unlist(strsplit(if (is.null(text)) "" else text, "\n", fixed = TRUE)))
  lines <- stringr::str_squish(stringr::str_remove(lines, stringr::regex("^(question|q)?\\s*\\d+\\s*[.):-]\\s*", ignore_case = TRUE)))
  lines[nzchar(lines)]
}

# ---- THE TEXT OF EACH QUESTION IN ONE DOCUMENT (piece 2) --------------------------------
# Marking a question only stores WHERE the question itself sits (a row in `marks`). The stretch of text
# that belongs to each question is worked out from the marks every time it is needed, so it can never
# get out of step with them:
#   a question's text runs from the START of its mark to just before the START of the next mark
#   (or to the end of the document); text before the first mark is "Not under any question".
# Returns one row per stretch: q_no (NA for "Not under any question"), label, start, end (1-based, inclusive).
#
# Text you marked as "Not under any question" yourself (a mark with q_no = 0, as many as you like per
# document) is then CARVED OUT of whatever question it sits in: exactly the text you selected becomes
# "Not under any question", and the text after it goes back to the question it was in.
# `manual` is TRUE for those carved-out rows (`mark_start` = where that mark begins, to remove it).
qs_ranges <- function(questions, doc_name, doc_text) {
  rg <- qs_ranges_base(questions, doc_name, doc_text)
  rg$manual <- FALSE; rg$mark_start <- NA_integer_
  nm <- questions$marks[questions$marks$qcoder_file_name == doc_name & questions$marks$q_no == 0, ]
  for (j in order(nm$char_start)) {
    s <- nm$char_start[j]; e <- nm$char_end[j]
    parts <- lapply(seq_len(nrow(rg)), function(i) {
      r <- rg[i, ]
      if (r$end < s || r$start > e) return(r)          # this stretch is not touched
      left  <- r; left$end <- as.integer(s - 1L)
      mid   <- r; mid$q_no <- NA_integer_; mid$label <- qs_none_label
      mid$start <- as.integer(max(r$start, s)); mid$end <- as.integer(min(r$end, e))
      mid$answer_start <- mid$start; mid$manual <- TRUE; mid$mark_start <- as.integer(s)
      right <- r; right$start <- as.integer(e + 1L); right$answer_start <- as.integer(max(r$answer_start, e + 1L))
      dplyr::bind_rows(left, mid, right)
    })
    rg <- dplyr::bind_rows(parts)
    rg <- rg[rg$start <= rg$end, ]
  }
  rg[order(rg$start), ]
}

qs_ranges_base <- function(questions, doc_name, doc_text) {       # the question marks only
  len <- stringr::str_length(doc_text)
  m   <- questions$marks[questions$marks$qcoder_file_name == doc_name & questions$marks$q_no > 0, ]
  m   <- m[order(m$char_start), ]
  none <- "Not under any question"
  # answer_start: where the ANSWER begins, just after the marked question itself
  if (nrow(m) == 0) return(tibble::tibble(q_no = NA_integer_, label = none, start = 1L, end = as.integer(len), answer_start = 1L))
  out <- tibble::tibble(q_no = m$q_no, label = paste0("Q", m$q_no), start = as.integer(m$char_start),
                        end = as.integer(c(m$char_start[-1] - 1L, len)), answer_start = as.integer(m$char_end + 1L))
  if (m$char_start[1] > 1)
    out <- dplyr::bind_rows(tibble::tibble(q_no = NA_integer_, label = none, start = 1L,
                                           end = as.integer(m$char_start[1] - 1L), answer_start = 1L), out)
  out
}

# ---- WHICH QUESTION EACH CODED QUOTE BELONGS TO (piece 4) ----------------------------------
# Returns one label per row of the code table: "Teacher interview Q2", or "Not under any question".
# A quote belongs to the question whose stretch of text its FIRST character falls in.
# This fills the `question` column of the code table. The app recalculates it whenever quotes or question
# marks change (see questions_server), so the column is always right, also for quotes coded before the
# questions were marked.
qs_none_label <- "Not under any question"
qs_quote_questions <- function(codes, files, questions) {
  out <- rep(qs_none_label, nrow(codes))
  for (f in unique(codes$qcoder_file_name)) {
    txt <- files$qcoder_text[files$qcoder_file_name == f]
    sid <- questions$doc_scripts$script_id[questions$doc_scripts$qcoder_file_name == f]
    if (length(txt) != 1 || length(sid) == 0) next
    rg   <- qs_ranges(questions, f, txt)
    rows <- which(codes$qcoder_file_name == f)
    hit  <- findInterval(codes$char_start[rows], rg$start)          # which stretch each quote starts in
    q_no <- rg$q_no[pmax(hit, 1L)]
    name <- questions$scripts$script[questions$scripts$script_id == sid[1]][1]
    out[rows] <- ifelse(is.na(q_no) | hit == 0L, qs_none_label, paste0(name, " Q", q_no))
  }
  out
}

# ---- THE TEXT CHOSEN FOR AI CODING (piece 3) -----------------------------------------------
# `docs`:  document names to include (NULL or empty = all documents)
# `qkeys`: questions to include (NULL or empty = all text). A key is "<script_id>:<q_no>", or "none" for
#          text that is not under any question.
# Returns one row per stretch of text the AI may code:
#   qcoder_file_name, start, end (positions in the document), text, qkey, context (the question's wording, NA if none)
# The marked question itself is NOT part of the text: only the answer after it. The question's wording
# goes along as `context`, so the AI knows what was asked.
qs_segments <- function(files, questions, docs = NULL, qkeys = NULL) {
  if (length(docs) > 0) files <- files[files$qcoder_file_name %in% docs, ]
  out <- purrr::map(seq_len(nrow(files)), function(i) {
    f <- files$qcoder_file_name[i]; txt <- files$qcoder_text[i]
    if (is.na(txt) || !nzchar(txt)) return(NULL)
    sid <- questions$doc_scripts$script_id[questions$doc_scripts$qcoder_file_name == f][1]
    rg  <- qs_ranges(questions, f, txt)
    rg$qkey <- ifelse(is.na(rg$q_no), "none", paste0(sid, ":", rg$q_no))
    if (length(qkeys) > 0) rg <- rg[rg$qkey %in% qkeys, ]
    rg <- rg[rg$answer_start <= rg$end, ]
    if (nrow(rg) == 0) return(NULL)
    sq <- questions$script_questions[questions$script_questions$script_id %in% sid, ]
    tibble::tibble(qcoder_file_name = f, start = rg$answer_start, end = rg$end,
                   text = stringr::str_sub(txt, rg$answer_start, rg$end), qkey = rg$qkey,
                   context = sq$question[match(rg$q_no, sq$q_no)])
  })
  out <- dplyr::bind_rows(out)
  if (nrow(out) == 0) return(tibble::tibble(qcoder_file_name = character(), start = integer(), end = integer(),
                                            text = character(), qkey = character(), context = character()))
  out[nzchar(trimws(out$text)), ]
}

# Cut the chosen text into small chunks for "Train the model" (same sizes as before: up to 900 characters).
# Positions stay document positions, and each chunk keeps its question as context.
qs_training_chunks <- function(segs, chunk_chars = 900, min_chars = 40) {
  out <- purrr::map(seq_len(nrow(segs)), function(i) {
    ch <- qc_chunk_docs(tibble::tibble(qcoder_file_name = segs$qcoder_file_name[i], qcoder_text = segs$text[i]), chunk_chars, min_chars)
    if (nrow(ch) == 0) return(NULL)
    ch$start <- ch$start + segs$start[i] - 1; ch$end <- ch$end + segs$start[i] - 1
    ch$context <- segs$context[i]
    ch
  })
  dplyr::bind_rows(out)
}

# Arrange the chosen text into requests for the full run. Returns a list; each element is the text of ONE
# request to the model (one or more rows, each row a separate stretch the model must quote from).
#   - two documents are never put in one request
#   - the stretches of one document go together while they fit in `piece_chars`
#   - one stretch too long to fit is cut into overlapping pieces (see qc_split_docs), each its own request
# `seg` numbers the stretch each row came from, so the app can tell when a stretch is completely coded.
qs_requests <- function(segs, piece_chars) {
  if (nrow(segs) == 0) return(list())
  segs$seg <- seq_len(nrow(segs))
  reqs <- list()
  for (f in unique(segs$qcoder_file_name)) {
    cur <- NULL
    close_cur <- function() if (!is.null(cur)) { reqs[[length(reqs) + 1]] <<- cur; cur <<- NULL }
    for (i in which(segs$qcoder_file_name == f)) {
      row <- segs[i, ]
      if (nchar(row$text) > piece_chars) {            # too long: overlapping pieces, each its own request
        close_cur()
        p <- qc_split_docs(tibble::tibble(qcoder_file_name = f, qcoder_text = row$text), piece_chars)
        off <- row$start - 1
        p$start <- p$start + off; p$end <- p$end + off; p$fresh_from <- p$fresh_from + off
        p$qkey <- row$qkey; p$context <- row$context; p$seg <- row$seg
        for (k in seq_len(nrow(p))) reqs[[length(reqs) + 1]] <- p[k, ]
      } else {
        if (!is.null(cur) && sum(nchar(cur$text)) + nchar(row$text) > piece_chars) close_cur()
        cur <- dplyr::bind_rows(cur, row)
      }
    }
    close_cur()
  }
  reqs
}

# The block on the Code text page (right bar): link the document to a questionnaire, mark its questions.
questions_mark_ui <- function() {
  tagList(                                            # shown inside the "Interview questions" fold-out
    p(class = "small text-muted",
      "Select a question in the text, choose which question it is, and mark it. Each question can be marked once per document."),
    selectInput("qm_script", "Questionnaire for this document", choices = c("None" = ""), width = "100%"),
    selectInput("qm_question", "Question", choices = character(0), width = "100%"),
    actionButton("qm_mark", "Mark selected text as this question", class = "btn-sm btn-outline-primary"),
    uiOutput("qm_list")
  )
}

questions_ui <- function() {
  tagList(
    hr(),
    h4("Interview questionnaires (optional)"),
    p(class = "text-muted",
      "If your interviews follow a script, enter its questions here and say which documents use it. ",
      "Later you can mark where each question sits in a document, and have the AI code only the questions you choose."),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header(textOutput("qs_form_title", inline = TRUE)),
        textInput("qs_name", "Questionnaire name", width = "100%", placeholder = "For example: Teacher interview"),
        textAreaInput("qs_text", "Questions, one per line (they are numbered in this order)", rows = 8, width = "100%",
                      placeholder = "How long have you been teaching?\nWhat does a normal working day look like?"),
        fileInput("qs_csv", "Or fill the box from a .csv file (one question per row, first column)", accept = ".csv", width = "100%"),
        checkboxInput("qs_csv_header", "The first row of the .csv is a heading, not a question", value = TRUE),
        selectizeInput("qs_docs", "Documents that use this questionnaire", choices = NULL, multiple = TRUE, width = "100%",
                       options = list(plugins = list("remove_button"), placeholder = "Choose documents (you can add them later)")),
        div(class = "d-flex gap-2",
            actionButton("qs_save", "Save questionnaire", class = "btn-primary"),
            actionButton("qs_clear", "Clear the form"))
      ),
      card(
        card_header("Saved questionnaires"),
        uiOutput("qs_list")
      )
    )
  )
}

questions_server <- function(input, output, session, store) {

  editing <- reactiveVal(NULL)                        # script_id being edited, or NULL when making a new one

  output$qs_form_title <- renderText({
    id <- editing()
    if (is.null(id)) "New questionnaire"
    else paste0("Editing '", store$questions$scripts$script[store$questions$scripts$script_id == id][1], "'")
  })

  observe({                                           # the document choices follow the loaded files
    keep <- isolate(input$qs_docs)
    updateSelectizeInput(session, "qs_docs", choices = store$files$qcoder_file_name,
                         selected = keep[keep %in% store$files$qcoder_file_name])
  })

  clear_form <- function() {
    editing(NULL)
    updateTextInput(session, "qs_name", value = "")
    updateTextAreaInput(session, "qs_text", value = "")
    updateSelectizeInput(session, "qs_docs", selected = character(0))
    shinyjs::reset("qs_csv")
  }
  observeEvent(input$qs_clear, clear_form())

  # ---- fill the box from a .csv: first column, one question per row. You still see and edit it before saving ----
  observeEvent(input$qs_csv, {
    rows <- tryCatch(
      readr::read_csv(input$qs_csv$datapath, col_names = isTRUE(input$qs_csv_header), col_types = readr::cols(.default = "c"),
                      show_col_types = FALSE),
      error = function(e) { showNotification(paste("Could not read the file:", conditionMessage(e)), type = "error"); NULL })
    if (is.null(rows) || ncol(rows) == 0) return()
    q <- qs_parse(paste(rows[[1]][!is.na(rows[[1]])], collapse = "\n"))
    if (length(q) == 0) { showNotification("No questions found in the first column of that file.", type = "warning"); return() }
    updateTextAreaInput(session, "qs_text", value = paste(q, collapse = "\n"))
    showNotification(paste0(length(q), " question(s) put in the box. Check them, then click 'Save questionnaire'."), duration = 6)
  })

  # ---- save (new or edited) ----
  observeEvent(input$qs_save, {
    name <- stringr::str_squish(input$qs_name)
    q    <- qs_parse(input$qs_text)
    all  <- store$questions
    id   <- editing()
    if (!nzchar(name))  { showNotification("Give the questionnaire a name first.", type = "warning"); return() }
    if (length(q) == 0) { showNotification("Type or paste at least one question.", type = "warning"); return() }
    others <- all$scripts[!all$scripts$script_id %in% id, ]
    if (tolower(name) %in% tolower(others$script)) {
      showNotification(paste0("A questionnaire called '", name, "' already exists."), type = "warning"); return()
    }
    if (!is.null(id) && any(all$marks$script_id == id & all$marks$q_no > length(q))) {
      showNotification("Questions that are already marked in a document cannot be removed. Add questions at the end instead.",
                       type = "warning", duration = 8); return()
    }
    if (is.null(id)) {
      id <- max(c(0L, all$scripts$script_id)) + 1L
      all$scripts <- dplyr::bind_rows(all$scripts, tibble::tibble(script_id = id, script = name, created = as.character(Sys.time())))
    } else {
      all$scripts$script[all$scripts$script_id == id] <- name
    }
    all$script_questions <- dplyr::bind_rows(
      all$script_questions[all$script_questions$script_id != id, ],
      tibble::tibble(script_id = rep(id, length(q)), q_no = seq_along(q), question = q))

    docs  <- input$qs_docs[input$qs_docs %in% store$files$qcoder_file_name]
    moved <- all$doc_scripts$qcoder_file_name[all$doc_scripts$qcoder_file_name %in% docs & all$doc_scripts$script_id != id]
    all$doc_scripts <- dplyr::bind_rows(                # a document uses ONE questionnaire: the newest choice wins
      all$doc_scripts[all$doc_scripts$script_id != id & !all$doc_scripts$qcoder_file_name %in% docs, ],
      tibble::tibble(qcoder_file_name = docs, script_id = rep(id, length(docs))))
    all$marks <- all$marks[!(all$marks$qcoder_file_name %in% moved), ]          # a moved document's old marks no longer apply
    store$questions <- all
    clear_form()
    showNotification(paste0("Questionnaire '", name, "' saved: ", length(q), " question(s), ", length(docs), " document(s).",
                            if (length(moved) > 0) paste0(" Moved from another questionnaire: ", paste(moved, collapse = ", "), ".") else ""),
                     duration = 6)
  })

  # ---- the saved questionnaires ----
  output$qs_list <- renderUI({
    all <- store$questions
    if (nrow(all$scripts) == 0) return(p(class = "text-muted", "No questionnaires yet."))
    btn <- function(label, act, id, class) tags$button(
      type = "button", class = paste("btn btn-sm", class),
      onclick = sprintf("Shiny.setInputValue('qs_act', {id: %d, act: '%s'}, {priority: 'event'})", id, act), label)
    lapply(seq_len(nrow(all$scripts)), function(i) {
      id   <- all$scripts$script_id[i]
      qs   <- all$script_questions[all$script_questions$script_id == id, ]
      qs   <- qs[order(qs$q_no), ]
      docs <- all$doc_scripts$qcoder_file_name[all$doc_scripts$script_id == id]
      div(class = "border rounded p-2 mb-2",
        div(class = "d-flex justify-content-between align-items-start gap-2",
            strong(all$scripts$script[i]),
            div(class = "d-flex gap-1", btn("Edit", "edit", id, "btn-outline-secondary"), btn("Delete", "delete", id, "btn-outline-danger"))),
        tags$ol(class = "small mb-1 mt-1", lapply(qs$question, tags$li)),
        p(class = "small text-muted mb-0",
          if (length(docs) == 0) "Not used by any document yet."
          else paste0("Used by ", length(docs), " document(s): ", paste(docs, collapse = ", "))))
    })
  })

  delete_id <- reactiveVal(NULL)
  observeEvent(input$qs_act, {
    a <- input$qs_act; all <- store$questions
    if (!a$id %in% all$scripts$script_id) return()
    name <- all$scripts$script[all$scripts$script_id == a$id][1]
    if (a$act == "edit") {
      editing(a$id)
      qs <- all$script_questions[all$script_questions$script_id == a$id, ]
      updateTextInput(session, "qs_name", value = name)
      updateTextAreaInput(session, "qs_text", value = paste(qs$question[order(qs$q_no)], collapse = "\n"))
      updateSelectizeInput(session, "qs_docs", selected = all$doc_scripts$qcoder_file_name[all$doc_scripts$script_id == a$id])
    } else if (a$act == "delete") {
      delete_id(a$id)
      n_marks <- sum(all$marks$script_id == a$id)
      showModal(modalDialog(
        title = paste0("Delete questionnaire '", name, "'?"),
        p("Its questions are removed, and its documents no longer use a questionnaire.",
          if (n_marks > 0) paste0(" The ", n_marks, " place(s) where its questions are marked in documents are removed too.")),
        p(class = "text-muted small", "Your documents, codes and quotes are not affected."),
        footer = tagList(modalButton("Cancel"), actionButton("qs_delete_confirm", "Delete", class = "btn-danger")),
        easyClose = TRUE))
    }
  })
  # =================== PIECE 4: the `question` column of the code table ===================
  # Kept in step automatically: runs again whenever a quote is added or changed, a question is marked,
  # moved or removed, or a document changes questionnaire. It only writes when something really differs.
  observe({
    codes <- store$codes
    new   <- qs_quote_questions(codes, store$files, store$questions)
    old   <- if ("question" %in% names(codes)) codes$question else NULL
    if (!identical(old, new)) store$codes$question <- new
  })

  # =================== PIECE 2: mark the questions in a document (Code text page) ===================
  doc_now    <- reactive({ f <- input$active_file; if (is.null(f) || !nzchar(f)) NULL else f })
  doc_script <- reactive({                            # the questionnaire of the open document (NULL if none)
    f <- doc_now(); if (is.null(f)) return(NULL)
    id <- store$questions$doc_scripts$script_id[store$questions$doc_scripts$qcoder_file_name == f]
    if (length(id) == 0) NULL else id[1]
  })
  doc_marks <- reactive({
    f <- doc_now(); if (is.null(f)) return(store$questions$marks[0, ])
    m <- store$questions$marks[store$questions$marks$qcoder_file_name == f, ]
    m[order(m$char_start), ]
  })
  q_text <- function(script_id, q_no) {
    sq <- store$questions$script_questions
    sq <- sq[sq$script_id == script_id, ]
    sq$question[match(q_no, sq$q_no)]
  }

  observe({                                           # the two boxes follow the open document
    sc  <- store$questions$scripts
    id  <- doc_script()
    updateSelectInput(session, "qm_script", choices = c("None" = "", stats::setNames(as.character(sc$script_id), sc$script)),
                      selected = if (is.null(id)) "" else as.character(id))
    if (is.null(id)) { updateSelectInput(session, "qm_question", choices = character(0)); return() }
    sq   <- store$questions$script_questions[store$questions$script_questions$script_id == id, ]
    sq   <- sq[order(sq$q_no), ]
    done <- sq$q_no %in% doc_marks()$q_no
    lab  <- paste0("Q", sq$q_no, ". ", stringr::str_trunc(sq$question, 60), ifelse(done, "  [marked]", ""))
    keep <- isolate(input$qm_question)
    nxt  <- as.character(sq$q_no[!done][1])           # offer the first question that is not marked yet
    # the last choice marks the selected text itself as belonging to no question (value 0)
    updateSelectInput(session, "qm_question",
                      choices = c(stats::setNames(as.character(sq$q_no), lab), stats::setNames("0", qs_none_label)),
                      selected = if (!is.na(nxt)) nxt else keep)
  })

  observeEvent(input$qm_script, {                     # link the open document to a questionnaire (or to none)
    f <- doc_now(); if (is.null(f)) return()
    new <- if (nzchar(input$qm_script)) as.integer(input$qm_script) else NULL
    if (identical(new, doc_script())) return()        # nothing changed (the box was only refreshed)
    if (nrow(doc_marks()) > 0) {
      showNotification("This document has marked questions. Remove those marks before changing its questionnaire.",
                       type = "warning", duration = 6)
      updateSelectInput(session, "qm_script", selected = if (is.null(doc_script())) "" else as.character(doc_script()))
      return()
    }
    all <- store$questions
    all$doc_scripts <- all$doc_scripts[all$doc_scripts$qcoder_file_name != f, ]
    if (!is.null(new)) all$doc_scripts <- dplyr::bind_rows(all$doc_scripts, tibble::tibble(qcoder_file_name = f, script_id = new))
    store$questions <- all
  }, ignoreInit = TRUE)

  observeEvent(input$qm_mark, {
    f <- doc_now(); id <- doc_script(); sel <- input$sel
    if (is.null(f))   { showNotification("Open a document first.", type = "warning"); return() }
    if (is.null(id))  { showNotification("Choose a questionnaire for this document first.", type = "warning"); return() }
    if (is.null(sel)) { showNotification("Select the question in the text first.", type = "warning"); return() }
    if (is.null(input$qm_question) || !nzchar(input$qm_question)) {
      showNotification("Choose which question it is.", type = "warning"); return()
    }
    q <- as.integer(input$qm_question)
    if (q > 0 && q %in% doc_marks()$q_no) {           # a question once per document; "Not under any question" (0) as often as needed
      showNotification(paste0("Q", q, " is already marked in this document. Remove that mark first if it is in the wrong place."),
                       type = "warning", duration = 6); return()
    }
    all <- store$questions
    all$marks <- dplyr::bind_rows(all$marks, tibble::tibble(
      qcoder_file_name = f, script_id = id, q_no = q,
      char_start = as.integer(sel$start), char_end = as.integer(sel$end), created = as.character(Sys.time())))
    store$questions <- all
    session$sendCustomMessage("clear_sel", list())
  })

  observeEvent(input$qm_remove, {
    f <- doc_now(); if (is.null(f)) return()
    all <- store$questions
    a   <- input$qm_remove                            # q = the question number, or 0 with `start` for a "Not under any question" mark
    gone <- all$marks$qcoder_file_name == f &
      (if (a$q > 0) all$marks$q_no == a$q else all$marks$q_no == 0 & all$marks$char_start == a$start)
    all$marks <- all$marks[!gone, ]
    store$questions <- all
  })

  # what is marked in this document, and how the document is divided as a result
  output$qm_list <- renderUI({
    f <- doc_now(); id <- doc_script()
    if (is.null(f) || is.null(id)) return(NULL)
    txt <- store$files$qcoder_text[store$files$qcoder_file_name == f][1]
    rg  <- qs_ranges(store$questions, f, txt)
    n_q <- sum(store$questions$script_questions$script_id == id)
    tagList(
      p(class = "small mt-3 mb-1", strong(paste0(length(unique(stats::na.omit(rg$q_no))), " of ", n_q,
                                                 " questions marked. The document is divided like this:"))),
      lapply(seq_len(nrow(rg)), function(i) {
        size  <- paste0(format(rg$end[i] - rg$start[i] + 1L, big.mark = ","), " characters")
        x_btn <- function(q, start) tags$span(
          style = "cursor: pointer; font-weight: bold;", title = "Remove this mark",
          onclick = sprintf("Shiny.setInputValue('qm_remove', {q: %d, start: %d}, {priority: 'event'})", q, start), "x")
        if (is.na(rg$q_no[i])) return(div(                       # no question: by default (grey), or marked by you (with an x)
          class = "small text-muted mb-1 d-flex justify-content-between gap-2",
          span(paste0(rg$label[i], if (rg$manual[i]) " (marked by you)" else "", ": ", size)),
          if (rg$manual[i]) x_btn(0L, rg$mark_start[i])))
        again <- rg$q_no[i] %in% rg$q_no[seq_len(i - 1)]         # the same question carrying on after a carved-out part
        div(class = "small mb-1 d-flex justify-content-between gap-2",
          span(tags$strong(style = "color: var(--qcoder-q);", paste0("Q", rg$q_no[i])), " ",
               if (again) "(continued)" else stringr::str_trunc(q_text(id, rg$q_no[i]), 50),
               tags$span(class = "text-muted", paste0(" (", size, ")"))),
          if (!again) x_btn(rg$q_no[i], 0L))
      }))
  })

  # paint the marked questions in the document (violet, underlined: codes stay green, unreviewed orange)
  observe({
    m <- doc_marks(); id <- doc_script()
    session$sendCustomMessage("paint_questions", list(
      start = as.list(m$char_start), end = as.list(m$char_end),
      none  = as.list(m$q_no == 0),                   # "Not under any question" marks are painted grey, not violet
      label = as.list(if (nrow(m) == 0 || is.null(id)) character(0)
                      else ifelse(m$q_no == 0, qs_none_label,
                                  paste0("Question ", m$q_no, ": ", stringr::str_trunc(q_text(id, m$q_no), 80))))))
  })

  observeEvent(input$qs_delete_confirm, {
    id <- delete_id(); req(id); removeModal(); delete_id(NULL)
    all <- store$questions
    all$scripts          <- all$scripts[all$scripts$script_id != id, ]
    all$script_questions <- all$script_questions[all$script_questions$script_id != id, ]
    all$doc_scripts      <- all$doc_scripts[all$doc_scripts$script_id != id, ]
    all$marks            <- all$marks[all$marks$script_id != id, ]
    store$questions <- all
    if (identical(editing(), id)) clear_form()
    showNotification("Questionnaire deleted.", duration = 3)
  })
}

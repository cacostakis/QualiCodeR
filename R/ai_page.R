# ---------------------------------------------------------------------------------------
# 4. AI open coding page.  STEP 4b: "Train the model" runs one batch; each quote becomes a review
# card (edit the code, Accept / Reject / Not sure). Decisions are saved in the project. The working parts (chunk, prompt, ask, locate) are in R/ai_core.R.
# ---------------------------------------------------------------------------------------

ai_page_ui <- function() {
  nav_panel_hidden(
    value = "ai",
    h4("4. AI"),

    # ---- first: what should the AI do, and with which model. The settings of the chosen function appear below. ----
    card(
      layout_columns(
        col_widths = c(7, 5),
        radioButtons(
          "ai_mode", "What should the AI do?", width = "100%",
          # Nothing is chosen when the page opens, so the page starts short: the settings of a function
          # only appear once you pick it.
          choiceNames = list(
            HTML("<strong>Find interview questions</strong><br><span class='text-muted small'>The AI suggests where each question of a questionnaire is asked in each document. You confirm.</span>"),
            HTML("<strong>Open coding of a theme</strong><br><span class='text-muted small'>The AI proposes its own codes for one theme. It is shown the codes and quotes already in that theme (yours, and AI ones you accepted), but <em>not</em> the rest of your codebook.</span>"),
            HTML("<strong>Coding with your existing codebook</strong><br><span class='text-muted small'>The AI may only apply codes you already have. Coming later.</span>")),
          choiceValues = c("questions", "open", "closed"), selected = character(0)),
        div(
          selectInput("ai_model", "Model (runs on your computer, through Ollama)", choices = c("Choose a model..." = ""), width = "100%"),
          uiOutput("ai_ollama_note"),
          actionButton("ai_refresh", "Check for models", icon = icon("rotate"), class = "btn-sm btn-outline-secondary"))
      )
    ),

    # ---- open coding of a theme ----
    conditionalPanel(
      condition = "input.ai_mode == 'open'",
      h4(class = "mt-4", icon("tags"), " Open coding of a theme"),                 # heading: which function is showing
      p(class = "text-muted",
        "Choose a theme and describe it. The model suggests coded quotes in small batches. You accept, edit or reject ",
        "them, and each batch shows it more of what you mean."),
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header("Setup"),
          selectInput("ai_theme", "Theme to code", choices = c("Choose a theme..." = "")),
          textAreaInput("ai_theme_def", "Theme definition (the AI is told this)", rows = 4, width = "100%"),
          div(class = "d-flex gap-2 align-items-center",
              actionButton("ai_def_save", "Save definition", class = "btn-sm btn-outline-primary"),
              uiOutput("ai_def_status", inline = TRUE)),
          uiOutput("ai_theme_context"),
          hr(),
          p(strong("Text to code")),
          p(class = "text-muted small",
            "Leave both boxes empty to code all the text. Choose documents, interview questions, or both, and the AI ",
            "reads only that text: the answers to the chosen questions, in the chosen documents. ",
            "The example quotes it learns from are limited to that same text. ",
            "This applies to training and to the full run."),
          selectizeInput("ai_docs", "Documents", choices = NULL, multiple = TRUE, width = "100%",
                         options = list(plugins = list("remove_button"), placeholder = "All documents")),
          selectizeInput("ai_questions", "Interview questions", choices = NULL, multiple = TRUE, width = "100%",
                         options = list(plugins = list("remove_button"), placeholder = "All text")),
          uiOutput("ai_scope_note")
        ),
        card(
          card_header("Run"),
          uiOutput("ai_checklist"),
          hr(),
          p(strong("1. Train the model")),
          p(class = "text-muted small",
            "Start here. The AI reads a small sample of your text and proposes coded quotes for this theme. Review them: ",
            "edit the code, accept or reject. Each round teaches it what you mean. Do this at least once, and ",
            "ideally several times, before coding the full text."),
          div(class = "d-flex gap-2 align-items-end flex-wrap",
              div(style = "width: 170px;",
                  numericInput("ai_n", "Quotes to ask for (1-10)", value = 5, min = 1, max = 10, step = 1, width = "100%")),
              shinyjs::disabled(actionButton("ai_generate", "Train the model", icon = icon("play"), class = "btn-primary mb-3"))),
          hr(),
          p(strong("2. Code full text")),
          p(class = "text-muted small",
            "Use this once the last batches looked good. The AI codes all the chosen text for this theme. Its quotes ",
            "arrive with the status 'unreviewed', so you can review them in the Codebook. ",
            "For better results, first train the model or code some text in this theme yourself."),
          div(class = "d-flex gap-2 flex-wrap",
              shinyjs::disabled(actionButton("ai_full", "Code full text", icon = icon("forward"))),
              shinyjs::hidden(actionButton("ai_full_cancel", "Cancel the run (keeps what was found)", icon = icon("stop"),
                                           class = "btn-outline-danger"))),
          uiOutput("ai_full_note")
        )
      ),
      uiOutput("ai_batch")                            # the latest batch of proposed quotes
    ),

    # ---- find interview questions (R/ai_questions.R) ----
    conditionalPanel(
      condition = "input.ai_mode == 'questions'",
      h4(class = "mt-4", icon("magnifying-glass"), " Find interview questions"),   # heading: which function is showing
      qf_ui()
    )
  )
}

ai_page_server <- function(input, output, session, store) {

  nz <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)

  # the "existing codebook" mode is shown but cannot be chosen yet
  session$onFlushed(function() {
    shinyjs::runjs("$('input[name=ai_mode][value=closed]').prop('disabled', true).closest('label').css({opacity: 0.55, cursor: 'not-allowed'});")
  }, once = TRUE)

  # ---- Ollama and the model list ----
  ollama <- reactiveVal(NULL)                       # NULL = not checked yet
  check_ollama <- function() ollama(qc_ollama_check())
  observeEvent(input$ai_refresh, check_ollama())

  local_models <- reactive({ o <- ollama(); if (is.null(o) || !o$ok) character(0) else o$models[!qc_is_cloud_model(o$models)] })
  cloud_models <- reactive({ o <- ollama(); if (is.null(o) || !o$ok) character(0) else o$models[qc_is_cloud_model(o$models)] })

  observe({
    lm   <- local_models()
    keep <- isolate(input$ai_model)
    updateSelectInput(session, "ai_model", choices = c("Choose a model..." = "", lm),
                      selected = if (nz(keep) && keep %in% lm) keep else "")
  })

  output$ai_ollama_note <- renderUI({
    o <- ollama()
    if (is.null(o)) return(p(class = "text-muted small", "Not checked yet."))
    if (!o$ok) return(div(class = "alert alert-warning py-2 small",
      "Could not reach Ollama. Install it from ollama.com, make sure it is running, then click 'Check for models'."))
    lm <- local_models(); cl <- cloud_models()
    tagList(
      if (length(lm) == 0)
        p(class = "text-muted small", "No local models installed. In a terminal, for example: ", code("ollama pull llama3.1"))
      else p(class = "text-muted small", length(lm), " local model(s) found."),
      if (length(cl) > 0)
        p(class = "text-muted small", icon("cloud"), " Hidden cloud model(s): ", paste(cl, collapse = ", "),
          ". These run on ollama.com's servers, so your text would leave this computer.")
    )
  })

  # ---- themes and their definitions ----
  observe({
    th   <- store$themes
    keep <- isolate(input$ai_theme)
    if (nrow(th) == 0) {
      ch <- c("No themes yet - add one in the Codebook" = "")
    } else {
      paths <- vapply(th$theme_id, function(i) th_path(th, i), character(1))
      o     <- order(tolower(paths))
      ch    <- c("Choose a theme..." = "", stats::setNames(as.character(th$theme_id[o]), paths[o]))
    }
    updateSelectInput(session, "ai_theme", choices = ch, selected = if (nz(keep) && keep %in% ch) keep else "")
  })

  theme_id   <- reactive({ x <- input$ai_theme; if (nz(x)) as.integer(x) else NULL })
  stored_def <- function(id) {
    d <- store$themes$definition[store$themes$theme_id == id]
    if (length(d) == 0 || is.na(d[1])) "" else d[1]
  }
  def_dirty <- reactive({
    id <- theme_id(); if (is.null(id)) return(FALSE)
    !identical(trimws(if (is.null(input$ai_theme_def)) "" else input$ai_theme_def), trimws(stored_def(id)))
  })

  observeEvent(input$ai_theme, {                      # show the chosen theme's saved definition
    id <- theme_id()
    updateTextAreaInput(session, "ai_theme_def", value = if (is.null(id)) "" else stored_def(id))
  }, ignoreNULL = FALSE)

  observeEvent(input$go_ai, {                         # on opening the page: look for Ollama; pick up Codebook edits
    if (is.null(ollama())) check_ollama()
    id <- isolate(theme_id())
    if (!is.null(id) && !isolate(def_dirty())) updateTextAreaInput(session, "ai_theme_def", value = stored_def(id))
  }, ignoreInit = TRUE)

  observeEvent(input$ai_def_save, {
    id <- theme_id()
    if (is.null(id)) { showNotification("Choose a theme first.", type = "warning"); return() }
    store$themes$definition[store$themes$theme_id == id] <- trimws(input$ai_theme_def)
    showNotification("Definition saved.", duration = 2)
  })
  output$ai_def_status <- renderUI({
    if (is.null(theme_id())) return(NULL)
    if (def_dirty()) span(class = "small", style = "color: var(--qcoder-warn);", "Edited, not saved yet")
    else if (nzchar(trimws(stored_def(theme_id())))) span(class = "small text-muted", "Saved")
    else span(class = "small text-muted", "No definition yet")
  })

  output$ai_theme_context <- renderUI({
    id <- theme_id(); if (is.null(id)) return(NULL)
    th    <- store$themes
    codes <- sort(store$theme_codes$code[store$theme_codes$theme_id == id])
    subs  <- th$theme[!is.na(th$parent_id) & th$parent_id == id]
    div(class = "small text-muted mt-2",
        p(strong("Already in this theme: "), if (length(codes)) paste(codes, collapse = ", ") else "no codes yet"),
        if (length(subs)) p(strong("Sub-themes: "), paste(subs, collapse = ", ")),
        p(em("The AI is shown these codes with their quotes (including codes in the sub-themes), so it can reuse a code ",
             "that fits or propose a new one. You decide what to keep.")))
  })

  # ---- what is still missing before the AI can run ----
  ready_items <- reactive({
    o <- ollama(); id <- theme_id(); fake <- fake_model()
    list("Ollama is running"              = fake || (!is.null(o) && o$ok),
         "A local model is chosen"        = fake || nz(input$ai_model),
         "At least one document is loaded" = nrow(store$files) > 0,
         "A theme is chosen"              = !is.null(id),
         "The theme has a saved definition" = !is.null(id) && nzchar(trimws(stored_def(id))))
  })
  output$ai_checklist <- renderUI({
    items <- ready_items()
    tagList(
      tags$ul(class = "list-unstyled mb-0",
        lapply(names(items), function(n) tags$li(
          if (items[[n]]) span(style = "color: var(--bs-primary);", icon("circle-check")) else span(class = "text-muted", icon("circle")),
          " ", n))),
      if (fake_model()) p(class = "small mb-0 mt-2", style = "color: var(--qcoder-warn);",
        "Test mode: a fake model is answering, not Ollama (options(qcoder.ask) is set)."))
  })

  # ---- STEP 4a: "Train the model" asks for a batch of quotes. The kept quotes become cards waiting for review (see 4b) ----
  # Test mode: options(qcoder.ask = function(system, user) ...) answers instead of Ollama.
  fake_model <- function() !is.null(getOption("qcoder.ask"))
  ready      <- reactive(all(unlist(ready_items())))
  observe(shinyjs::toggleState("ai_generate", condition = ready()))

  batch <- reactiveVal(NULL)                          # the latest batch (kept in this session only)

  # What is already coded for a theme. Used by "Train the model" and by "Code full text".
  #   mine = quotes YOU coded with a code that sits in this theme (or one of its sub-themes)
  #   acc  = AI quotes you accepted for this theme while training
  theme_material <- function(id) {
    earlier  <- store$proposed_codes[store$proposed_codes$theme_id == id, ]
    in_theme <- store$theme_codes$code[store$theme_codes$theme_id %in% c(id, th_descendants(store$themes, id))]
    mine     <- store$codes[store$codes$code %in% in_theme & store$codes$status == "accepted", ]
    acc      <- earlier[earlier$status == "accepted", ]
    cols     <- c("qcoder_file_name", "char_start", "char_end", "code")
    # What the AI is SHOWN is limited to the text chosen under "Text to code": only example quotes and
    # rejected examples that lie in the chosen documents / questions. (With nothing chosen, all are shown.)
    ex_mine  <- mine[in_scope(mine$qcoder_file_name, mine$char_start, mine$char_end), ]
    ex_acc   <- acc[in_scope(acc$qcoder_file_name, acc$char_start, acc$char_end), ]
    bad      <- store$ai_feedback[store$ai_feedback$theme_id == id, ]
    if (nrow(bad) > 0) {                              # a rejected pair has no positions stored: find its quote in the document
      at <- lapply(seq_len(nrow(bad)), function(i) {
        txt <- store$files$qcoder_text[store$files$qcoder_file_name == bad$qcoder_file_name[i]]
        if (length(txt) != 1) c(NA, NA) else stringr::str_locate(txt, stringr::fixed(bad$quote[i]))[1, ]
      })
      s <- vapply(at, `[`, numeric(1), 1); e <- vapply(at, `[`, numeric(1), 2)
      bad <- bad[is.na(s) | in_scope(bad$qcoder_file_name, s, e), ]     # kept if it cannot be found
    }
    list(examples = dplyr::distinct(dplyr::bind_rows(ex_mine[, c("code", "quote")], ex_acc[, c("code", "quote")])),   # shown to the AI: each code with its quotes (each pair once)
         coded    = dplyr::bind_rows(mine[, cols], earlier[, cols]),                           # a proposal repeating one of these is discarded (never limited)
         bad      = bad,                                                                       # shown to the AI as "not like this"
         accepted = acc)                                                                       # all AI quotes you accepted (they enter the code table whatever is chosen)
  }

  # Does a quote (document + positions) touch the text chosen under "Text to code"?
  in_scope <- function(file, start, end) {
    if (length(file) == 0) return(logical(0))
    if (length(input$ai_docs) == 0 && length(input$ai_questions) == 0) return(rep(TRUE, length(file)))
    s <- scope_segments()
    vapply(seq_along(file), function(i)
      isTRUE(any(s$qcoder_file_name == file[i] & s$start <= end[i] & s$end >= start[i])), logical(1))
  }

  # ---- TEXT TO CODE: which documents and which interview questions (empty = everything) ----
  observe({
    keep <- isolate(input$ai_docs)
    updateSelectizeInput(session, "ai_docs", choices = store$files$qcoder_file_name,
                         selected = keep[keep %in% store$files$qcoder_file_name])
  })
  observe({                                           # the questions, grouped by questionnaire
    q <- store$questions; keep <- isolate(input$ai_questions)
    groups <- lapply(seq_len(nrow(q$scripts)), function(i) {
      sq <- q$script_questions[q$script_questions$script_id == q$scripts$script_id[i], ]
      sq <- sq[order(sq$q_no), ]
      as.list(stats::setNames(paste0(sq$script_id, ":", sq$q_no),
                              paste0(q$scripts$script[i], " Q", sq$q_no, ". ", stringr::str_trunc(sq$question, 60))))
    })
    names(groups) <- q$scripts$script
    ch <- c(groups[lengths(groups) > 0], list(Other = list("Not under any question" = "none")))
    updateSelectizeInput(session, "ai_questions", choices = ch, selected = keep[keep %in% unlist(ch)])
  })

  # the stretches of text the AI may code (see qs_segments in R/questions.R)
  scope_segments <- reactive(qs_segments(store$files, store$questions, input$ai_docs, input$ai_questions))

  output$ai_scope_note <- renderUI({
    s <- scope_segments()
    chosen <- length(input$ai_docs) > 0 || length(input$ai_questions) > 0
    if (nrow(s) == 0) return(p(class = "small", style = "color: var(--qcoder-warn);",
      "No text matches this choice. Check that the chosen questions are marked in the chosen documents."))
    # chosen questions that are not marked in a document that uses their questionnaire
    q    <- store$questions
    docs <- if (length(input$ai_docs) > 0) input$ai_docs else store$files$qcoder_file_name
    gaps <- unlist(lapply(setdiff(input$ai_questions, "none"), function(k) {
      sid  <- as.integer(sub(":.*$", "", k))
      uses <- intersect(q$doc_scripts$qcoder_file_name[q$doc_scripts$script_id == sid], docs)
      miss <- setdiff(uses, s$qcoder_file_name[s$qkey == k])
      if (length(miss) > 0) paste0("Q", sub("^.*:", "", k), " in ", paste(miss, collapse = ", "))
    }))
    tagList(
      p(class = "small mb-1", paste0(if (chosen) "Chosen text: " else "All text: ",
                                     format(sum(nchar(s$text)), big.mark = ","), " characters in ",
                                     length(unique(s$qcoder_file_name)), " document(s).")),
      if (length(gaps) > 0) p(class = "small", style = "color: var(--qcoder-warn);",
        paste0("Not marked in the document, so not coded: ", paste(gaps, collapse = "; "), ".")))
  })

  observeEvent(input$ai_generate, {
    if (!ready()) { showNotification("Finish the checklist first.", type = "warning"); return() }
    pool <- qs_training_chunks(scope_segments())      # training reads the same chosen text, a small sample at a time
    if (nrow(pool) == 0) { showNotification("No text matches the documents and questions you chose.", type = "warning"); return() }
    n <- suppressWarnings(as.integer(input$ai_n))
    if (length(n) != 1 || is.na(n) || n < 1 || n > 10) {
      showNotification("Choose a number of quotes from 1 to 10.", type = "warning"); return()
    }
    n_chunks <- if (n > 5) 4 else 3                   # chunks the model reads: one more when you ask for many quotes
    id      <- theme_id()
    th_name <- store$themes$theme[store$themes$theme_id == id][1]
    model   <- if (fake_model()) "test (fake model)" else input$ai_model
    run_id  <- max(c(0L, store$ai_runs$run_id)) + 1L
    round   <- sum(store$ai_runs$theme_id == id) + 1L                # batch number for this theme
    mat     <- theme_material(id)                     # STEP 4c: what is already coded for this theme
    notes   <- character()                            # what the working parts report while they run
    res <- withProgress(
      message = paste0("Asking the model for ", n, if (n == 1) " quote..." else " quotes..."),
      detail  = "This can take a minute. The app waits until the model answers.", value = NULL, {
        tryCatch(
          withCallingHandlers(
            qc_generate_batch(store$files, th_name, stored_def(id), model, n = n,
                              chunks = pool[sample(nrow(pool), min(n_chunks, nrow(pool))), ],
                              examples = mat$examples, bad_examples = mat$bad, existing = mat$coded, round = round),
            message = function(m) { notes <<- c(notes, trimws(conditionMessage(m))); invokeRestart("muffleMessage") }),
          error = function(e) {
            showNotification(paste("The AI run failed:", conditionMessage(e)), type = "error", duration = 10)
            NULL
          })
      })
    if (is.null(res)) return()
    res$notes <- setdiff(notes, qc_summarise_batch(res))          # the summary line is shown separately
    res$theme <- th_name; res$theme_id <- id; res$model <- model
    batch(res)

    # log the run, and put the kept quotes in the project as cards waiting for review
    store$ai_runs <- dplyr::bind_rows(store$ai_runs, tibble::tibble(
      run_id = run_id, created = as.character(Sys.time()), model = model, theme_id = id,
      theme_definition = stored_def(id), mode = paste0("open: training batch, asked for ", n),
      n_proposed = as.integer(res$n_asked), n_kept = nrow(res$proposed), n_discarded = nrow(res$dropped)))
    if (nrow(res$proposed) > 0) {
      first <- max(c(0L, store$proposed_codes$segment_id)) + 1L
      new <- res$proposed |>
        dplyr::mutate(segment_id = first + dplyr::row_number() - 1L, theme_id = id, run_id = run_id) |>
        dplyr::select(dplyr::all_of(names(empty_proposed())))
      store$proposed_codes <- dplyr::bind_rows(store$proposed_codes, new)
    }
  })

  # ---- STEP 4b: review cards. Edit the code wording, then Accept / Reject / Not sure ----
  # Cards waiting for review are the rows of store$proposed_codes with status "proposed".
  #   Accept   -> the row stays, status becomes "accepted" (with your wording of the code)
  #   Reject   -> the row is removed and the pair is kept in store$ai_feedback, with your reason
  #   Not sure -> the row is removed, nothing is recorded
  reject_reasons <- c("quote does not match the code", "quote too generic or broad",
                      "code does not match the theme", "code too generic or broad", "other")

  theme_rows <- reactive({                            # every AI row of the chosen theme
    id <- theme_id()
    if (is.null(id)) return(store$proposed_codes[0, ])
    store$proposed_codes[store$proposed_codes$theme_id == id, ]
  })

  drop_card <- function(sid) store$proposed_codes <- store$proposed_codes[store$proposed_codes$segment_id != sid, ]

  # Remember which card each code box belongs to, so a half-typed edit survives when another card is
  # accepted (the cards are redrawn), but is never reused for a different card.
  card_keys <- new.env()
  code_box_value <- function(row) {
    id  <- paste0("ai_code_", row$segment_id)
    key <- paste(row$qcoder_file_name, row$char_start, row$char_end, row$created)
    typed <- isolate(input[[id]])
    if (identical(card_keys[[id]], key) && !is.null(typed)) return(typed)
    assign(id, key, envir = card_keys)
    row$code
  }

  # The quote with about 30 words of the document either side: surrounding text is grey, the quote is
  # highlighted. Built as one HTML string so no stray spaces or line breaks appear.
  quote_in_context <- function(row, n_words = 30) {
    full <- store$files$qcoder_text[store$files$qcoder_file_name == row$qcoder_file_name]
    esc  <- htmltools::htmlEscape
    mark <- function(x) paste0("<mark style='background-color: rgba(73, 172, 87, 0.35); color: inherit; ",
                               "padding: 1px 2px; border-radius: 3px;'>", esc(x), "</mark>")
    if (length(full) != 1 || is.na(full))             # the document is no longer loaded: show the quote alone
      return(p(class = "mt-1 mb-2", style = "white-space: pre-wrap;", HTML(mark(row$quote))))
    ctx <- context_parts(full, row$char_start, row$char_end, n_words = n_words)
    p(class = "mt-1 mb-2", style = "white-space: pre-wrap; line-height: 1.6;", HTML(paste0(
      "<span style='opacity: 0.6;'>", if (ctx$cut_before) "... " else "", esc(ctx$before), "</span>",
      mark(ctx$quote),
      "<span style='opacity: 0.6;'>", esc(ctx$after), if (ctx$cut_after) " ..." else "", "</span>")))
  }

  card_button <- function(label, act, sid, class) tags$button(
    type = "button", class = paste("btn btn-sm mb-3", class),
    onclick = sprintf(paste0("Shiny.setInputValue('ai_card', {id: %d, act: '%s', ",
                             "code: document.getElementById('ai_code_%d').value}, {priority: 'event'})"), sid, act, sid),
    label)

  output$ai_batch <- renderUI({
    id <- theme_id(); if (is.null(id)) return(NULL)
    rows     <- theme_rows()
    waiting  <- rows[rows$status == "proposed", ]
    accepted <- rows[rows$status == "accepted", ]
    n_rej    <- sum(store$ai_feedback$theme_id == id)
    b        <- batch()
    if (!is.null(b) && !identical(b$theme_id, id)) b <- NULL          # the last batch was for another theme
    if (is.null(b) && nrow(rows) == 0 && n_rej == 0) return(NULL)     # nothing to show for this theme yet
    th_name <- store$themes$theme[store$themes$theme_id == id][1]

    card(
      class = "mt-3",
      card_header(paste0("Review proposed quotes for theme '", th_name, "'")),
      if (!is.null(b)) tagList(
        p(class = "small text-muted mb-2", paste0("Last batch: ", qc_summarise_batch(b), " Model: ", b$model, ".")),
        lapply(b$notes, function(n) div(class = "alert alert-warning py-2 small", n)),
        if (nrow(b$dropped) > 0) tags$details(
          class = "small text-muted mb-2",
          tags$summary(paste0(nrow(b$dropped), " discarded (click to see why)")),
          tags$ul(class = "mt-2", lapply(seq_len(nrow(b$dropped)), function(i) tags$li(
            tags$strong(b$dropped$reason[i]),
            paste0(": \"", qc_trunc(b$dropped$quote[i]), "\" coded as \"", b$dropped$code[i], "\""))))),
        tags$details(
          class = "small text-muted mb-2",
          tags$summary("Everything the AI was told in this batch (click to see)"),
          p(class = "mt-2 mb-1", paste0(
            "This is the complete message: the instructions, then the text it was asked to read. ",
            if (!is.null(b$tokens_in)) paste0("The model read ", b$tokens_in, " tokens; its memory was set to ", b$num_ctx, ". ")
            else paste0("Estimated size: about ", b$tokens_est, " tokens; the model's memory is set to ", b$num_ctx, ". "),
            b$examples_note)),
          tags$strong("Part 1: instructions, codes with example quotes, rejected examples"),
          tags$pre(class = "mt-1 p-2 border rounded", style = "white-space: pre-wrap; font-size: 0.8rem;", b$system_prompt),
          tags$strong("Part 2: the request and the text"),
          tags$pre(class = "mt-1 p-2 border rounded", style = "white-space: pre-wrap; font-size: 0.8rem;", b$user_prompt))),
      tags$style(HTML("
        .qc-ai-code label { color: var(--qcoder-accent); font-weight: 700; font-size: 0.78rem; letter-spacing: 0.05em; text-transform: uppercase; }
        .qc-ai-code input.form-control, .qc-ai-code input.form-control:focus {
          font-weight: 700; font-size: 1.05rem; color: var(--qcoder-accent-fg);
          background-color: var(--qcoder-accent-bg); border: 2px solid var(--qcoder-accent); }
      ")),
      p(class = "small mb-2", paste0("Waiting for review: ", nrow(waiting), ".  Accepted so far: ", nrow(accepted),
                                     ".  Rejected so far: ", n_rej, ".")),
      if (nrow(waiting) == 0)
        p(class = "text-muted", "Nothing is waiting for review. Click 'Train the model' for another batch.")
      else lapply(seq_len(nrow(waiting)), function(i) {
        row <- waiting[i, ]; sid <- row$segment_id
        div(class = "border rounded p-2 mb-2",
          div(class = "small text-muted", style = "overflow-wrap: anywhere;",
              paste0(row$qcoder_file_name, "  |  batch ", row$round)),
          quote_in_context(row),
          div(class = "d-flex gap-2 align-items-end flex-wrap",
            div(class = "qc-ai-code", style = "flex: 1; min-width: 220px;",
                textInput(paste0("ai_code_", sid), tagList(icon("tag"), " Code (edit the wording if you like)"),
                          value = code_box_value(row), width = "100%")),
            card_button("Accept",   "accept", sid, "btn-primary"),
            card_button("Reject",   "reject", sid, "btn-outline-danger"),
            card_button("Not sure", "unsure", sid, "btn-outline-secondary")))
      }),
      if (nrow(accepted) > 0) tags$details(
        class = "small text-muted",
        tags$summary(paste0(nrow(accepted), " accepted for this theme (click to see)")),
        tags$ul(class = "mt-2", lapply(seq_len(nrow(accepted)), function(i) tags$li(
          tags$strong(accepted$code[i]), paste0(": \"", qc_trunc(accepted$quote[i]), "\"")))))
    )
  })

  # ---- "Code full text" unlocks once a batch is fully reviewed with at least one accepted code ----
  # (the run itself is built in step 5; for now the button only says so)
  full_state <- reactive({
    rows <- theme_rows()
    # Only the checklist locks the button. Training first is advised, not required: the AI also learns
    # from quotes you coded yourself in this theme, and from training done earlier.
    if (!ready()) "Locked: finish the checklist first." else ""
  })
  # STEP 5: the full-text run itself is in R/ai_full.R
  # "Find interview questions" is in R/ai_questions.R
  qf_server(input, output, session, store, list(
    fake_questions = function() !is.null(getOption("qcoder.ask_questions"))))

  ai_full_server(input, output, session, store, list(
    theme_id = theme_id, stored_def = stored_def, fake_model = fake_model,
    full_state = full_state, theme_material = theme_material, segments = scope_segments))

  reject_id <- reactiveVal(NULL)                      # the card whose Reject box is open

  observeEvent(input$ai_card, {
    a   <- input$ai_card
    row <- store$proposed_codes[store$proposed_codes$segment_id == a$id & store$proposed_codes$status == "proposed", ]
    if (nrow(row) != 1) return()                      # the card is already gone
    if (a$act == "accept") {
      code <- trimws(if (is.null(a$code)) "" else a$code)
      if (!nzchar(code)) { showNotification("The code name can't be empty.", type = "warning"); return() }
      hit <- store$proposed_codes$segment_id == a$id
      store$proposed_codes$code[hit]   <- code
      store$proposed_codes$status[hit] <- "accepted"
    } else if (a$act == "unsure") {
      drop_card(a$id)
      showNotification("Dropped. Nothing was recorded.", duration = 2)
    } else if (a$act == "reject") {
      reject_id(a$id)
      showModal(modalDialog(
        title = "Reject this quote and code",
        p(class = "small text-muted", style = "white-space: pre-wrap;",
          paste0("\"", qc_trunc(row$quote, 300), "\" coded as \"", row$code, "\"")),
        radioButtons("ai_reject_reason", "Why? (the AI is told this in the next batch)",
                     choices = reject_reasons, selected = character(0)),
        textInput("ai_reject_note", "Short note (optional)", width = "100%"),
        footer = tagList(modalButton("Cancel"),
                         actionButton("ai_reject_confirm", "Reject", class = "btn-danger")),
        easyClose = TRUE))
    }
  })

  observeEvent(input$ai_reject_confirm, {
    sid <- reject_id(); req(sid)
    row <- store$proposed_codes[store$proposed_codes$segment_id == sid, ]
    removeModal(); reject_id(NULL)
    if (nrow(row) != 1) return()
    store$ai_feedback <- dplyr::bind_rows(store$ai_feedback, tibble::tibble(
      feedback_id      = max(c(0L, store$ai_feedback$feedback_id)) + 1L,
      run_id           = row$run_id,
      theme_id         = row$theme_id,
      qcoder_file_name = row$qcoder_file_name,
      quote            = row$quote,
      code             = row$code,                    # the code as the AI proposed it
      reason           = if (is.null(input$ai_reject_reason)) "" else input$ai_reject_reason,
      note             = trimws(if (is.null(input$ai_reject_note)) "" else input$ai_reject_note),
      model            = sub("^AI: ", "", row$coder),
      created          = as.character(Sys.time())))
    drop_card(sid)
  })

  invisible(list(ready = ready))
}

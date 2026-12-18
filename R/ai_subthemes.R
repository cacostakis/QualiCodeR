# ---------------------------------------------------------------------------------------
# AI-GENERATED SUB-THEMES (AI page).
#
# The user picks ONE existing theme and its definition (the definition works as the research question) and the text to
# read. The AI READS THE TEXT and develops its own sub-themes of that theme from what the participants say.
# It returns a list of  name // definition  only. It does NOT put codes into the sub-themes (that is for the user,
# in the Codebook), and it never works without a theme to work inside.
#
# What the AI is told (the instructions): the task, the theme and its definition, and what the theme already has: its
# sub-themes with their definitions and the codes (with their definitions) inside them, so it does not repeat them.
# Then it is sent the chosen text ("Documents" and "Interview questions", as in coding; nothing chosen = all text).
# If the text does not fit in the model's memory it is sent in several requests; each request is also told which
# sub-themes the earlier requests proposed, so the list grows without repeating itself.
#
# The list on screen shows EVERY sub-theme of the chosen theme, yours and the AI's, plus the new suggestions:
#   - new suggestions: ticked by default and EDITABLE (name and definition); the ticked ones are added by "Add to codebook"
#   - every sub-theme that already exists, yours or the AI's: locked (grey, ticked). It may hold codes, so it cannot be
#     removed here. Clicking one says to use the Codebook. (This keeps coded work from being deleted by accident.)
# Themes added here carry source = "AI: model" in the themes table (yours are empty).
# ---------------------------------------------------------------------------------------

st_schema <- function() list(
  type = "object", required = list("subthemes"),
  properties = list(subthemes = list(
    type = "array",
    items = list(type = "object", required = list("name", "definition"),
                 properties = list(
                   name       = list(type = "string", description = "Short sub-theme name, about 2 to 5 words"),
                   definition = list(type = "string", description = "One or two sentences: what is included in this sub-theme and what is not"))))))

# the instructions. existing: name, definition, codes (text);  proposed: names/definitions proposed by earlier requests of this run
st_prompt <- function(theme, definition, existing, proposed = NULL) {
  ex <- if (nrow(existing) == 0) "(none yet)" else paste(vapply(seq_len(nrow(existing)), function(i) paste0(
    "- ", existing$name[i], if (nzchar(existing$definition[i])) paste0(": ", existing$definition[i]) else "",
    if (nzchar(existing$codes[i])) paste0("\n  Codes inside it: ", existing$codes[i]) else ""), character(1)), collapse = "\n")
  pr <- if (is.null(proposed) || nrow(proposed) == 0) "" else paste0(
    "\nSUB-THEMES ALREADY PROPOSED FROM EARLIER TEXT IN THIS RUN (do not repeat them; add only new ones):\n",
    paste0("- ", proposed$name, ": ", proposed$definition, collapse = "\n"), "\n")
  paste0(
"You are helping a researcher develop sub-themes of ONE theme in a qualitative study, working from interview text.

THEME: ", theme, "
THEME DEFINITION: ", if (nzchar(definition)) definition else "(none given)", "

SUB-THEMES THIS THEME ALREADY HAS (the researcher's current structure; never repeat, rename or split these):
", ex, "
", pr, "
Task: READ the interview text you are sent, and develop your own sub-themes of this theme from what the participants actually say.
Guidance (use judgement):
- Look for REPEATING elements: ideas, experiences or concerns that come up more than once in the text, in the same or different words, ideally from different speakers or documents. Keep only those that answer, or fit within, this theme and its definition. A sub-theme gathers a set of repeating elements under one label.
- Do not build a sub-theme on a single passing remark.
- Sub-themes must differ clearly from each other and from the existing sub-themes. Two names for the same idea are ONE sub-theme.
- A name is usually 1 to 2 words, occasionally 3 or 4. It is a label for the repeating elements, not a sentence.
- The definition is one or two sentences about the sub-theme itself: which repeating elements it covers and what belongs in it. Write about the subject, never \"codes that...\".
- Propose as many as the text genuinely supports, and no more. If the text adds nothing new, answer with an empty subthemes list.
- Do not assign codes to the sub-themes. Only give names and definitions.")
}

# the text part of a request: the stretches of text, each with the interview question it answers when there is one
st_text_block <- function(chunks) paste0(
  "TEXT\n\n",
  paste0("[TEXT ", seq_len(nrow(chunks)), "]\n",
         ifelse("context" %in% names(chunks) & !is.na(chunks$context) & nzchar(chunks$context),
                paste0("(This text is the answer to the interview question: \"", chunks$context, "\".)\n"), ""),
         chunks$text, collapse = "\n\n"))

st_question_choices <- function(q) {                 # the interview questions, grouped by questionnaire (same as in coding)
  groups <- lapply(seq_len(nrow(q$scripts)), function(i) {
    sq <- q$script_questions[q$script_questions$script_id == q$scripts$script_id[i], ]; sq <- sq[order(sq$q_no), ]
    as.list(stats::setNames(paste0(sq$script_id, ":", sq$q_no), paste0(q$scripts$script[i], " Q", sq$q_no, ". ", stringr::str_trunc(sq$question, 60))))
  })
  names(groups) <- q$scripts$script
  c(groups[lengths(groups) > 0], list(Other = list("Not under any question" = "none")))
}

st_ui <- function() {
  tagList(
    h4(class = "mt-4", icon("sitemap"), " AI-generated sub-themes"),
    p(class = "text-muted",
      "Choose a theme and its definition (this works as the question the AI answers) and the text to read. The AI reads the text and ",
      "develops its own sub-themes of that theme, shown with what the theme already has. It suggests a name and a definition for each. ",
      "It does not move any codes: you do that in the Codebook."),
    layout_columns(
      col_widths = c(5, 7),
      card(
        card_header("Setup"),
        selectInput("st_theme", "Theme to divide into sub-themes", choices = c("Choose a theme..." = "")),
        textAreaInput("st_def", "Theme definition (the AI is told this)", rows = 3, width = "100%"),
        div(class = "d-flex gap-2 align-items-center mb-2",
            actionButton("st_def_save", "Save definition", class = "btn-sm btn-outline-primary"),
            uiOutput("st_def_status", inline = TRUE)),
        hr(),
        p(strong("Text to read")),
        p(class = "text-muted small", "Leave both boxes empty to read all the text. Or choose documents, interview questions, or both."),
        selectizeInput("st_docs", "Documents", choices = NULL, multiple = TRUE, width = "100%",
                       options = list(plugins = list("remove_button"), placeholder = "All documents")),
        selectizeInput("st_questions", "Interview questions", choices = NULL, multiple = TRUE, width = "100%",
                       options = list(plugins = list("remove_button"), placeholder = "All text")),
        uiOutput("st_context"),
        uiOutput("st_checklist"),
        shinyjs::disabled(actionButton("st_run", "Find sub-themes", icon = icon("play"), class = "btn-primary mt-2"))
      ),
      card(
        card_header("Sub-themes of this theme"),
        uiOutput("st_list")
      )
    )
  )
}

st_server <- function(input, output, session, store, h) {
  # h: ollama (reactive), is_fake (function), is_ready (function: Ollama and a model are OK)
  nz <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  sugg <- reactiveVal(NULL)                          # the latest suggestions: tibble(name, definition, model), not yet added
  info <- reactiveVal("")                            # one line about what the last run discarded

  # ---- the theme choice (themes up to level 2: a sub-theme must still fit within 3 levels) ----
  observe({
    th   <- store$themes
    keep <- isolate(input$st_theme)
    th   <- th[vapply(th$theme_id, function(i) th_depth(th, i) < 3L, logical(1)), ]
    ch <- if (nrow(th) == 0) c("No themes yet - add one in the Codebook" = "") else {
      paths <- vapply(th$theme_id, function(i) th_path(store$themes, i), character(1)); o <- order(tolower(paths))
      c("Choose a theme..." = "", stats::setNames(as.character(th$theme_id[o]), paths[o]))
    }
    updateSelectInput(session, "st_theme", choices = ch, selected = if (nz(keep) && keep %in% ch) keep else "")
  })
  tid <- reactive({ x <- input$st_theme; if (nz(x)) as.integer(x) else NULL })
  stored_def <- function(id) { d <- store$themes$definition[store$themes$theme_id == id]; if (length(d) == 0 || is.na(d[1])) "" else d[1] }
  observeEvent(input$st_theme, {
    sugg(NULL); info("")
    updateTextAreaInput(session, "st_def", value = if (is.null(tid())) "" else stored_def(tid()))
  }, ignoreNULL = FALSE)
  def_dirty <- reactive({ id <- tid(); if (is.null(id)) FALSE else !identical(trimws(input$st_def %||% ""), trimws(stored_def(id))) })
  observeEvent(input$st_def_save, {
    id <- tid(); if (is.null(id)) { showNotification("Choose a theme first.", type = "warning"); return() }
    store$themes$definition[store$themes$theme_id == id] <- trimws(input$st_def)
    showNotification("Definition saved.", duration = 2)
  })
  output$st_def_status <- renderUI({
    if (is.null(tid())) return(NULL)
    if (def_dirty()) span(class = "small", style = "color: var(--qcoder-warn);", "Edited, not saved yet")
    else if (nzchar(trimws(stored_def(tid())))) span(class = "small text-muted", "Saved")
    else span(class = "small text-muted", "No definition yet")
  })

  # ---- the text to read: documents and interview questions (empty = everything) ----
  observe({
    keep <- isolate(input$st_docs)
    updateSelectizeInput(session, "st_docs", choices = store$files$qcoder_file_name, selected = keep[keep %in% store$files$qcoder_file_name])
  })
  observe({
    keep <- isolate(input$st_questions); ch <- st_question_choices(store$questions)
    updateSelectizeInput(session, "st_questions", choices = ch, selected = keep[keep %in% unlist(ch)])
  })
  segs <- reactive(qs_segments(store$files, store$questions, input$st_docs, input$st_questions))

  # ---- what the AI is told about the chosen theme: its sub-themes, with the codes (and definitions) inside them ----
  material <- function(id) {
    th <- store$themes; tc <- store$theme_codes
    kids <- th[!is.na(th$parent_id) & th$parent_id == id, ]
    code_txt <- function(cd) { d <- store$code_defs$definition[match(cd, store$code_defs$code)]
                               paste0(cd, ifelse(!is.na(d) & nzchar(trimws(d)), paste0(" (", stringr::str_squish(d), ")"), ""), collapse = "; ") }
    tibble::tibble(
      name = kids$theme, definition = dplyr::coalesce(trimws(kids$definition), ""),
      codes = vapply(kids$theme_id, function(k) { cd <- sort(unique(tc$code[tc$theme_id %in% c(k, th_descendants(th, k))]))
                                                   if (length(cd) == 0) "" else code_txt(cd) }, character(1)))
  }
  ctx_guess <- function() {                          # the model's memory, for the "about N requests" line
    m <- if (is.function(getOption("qcoder.ask_subthemes"))) NULL else if (nz(input$ai_model)) input$ai_model else NULL
    tryCatch(qc_num_ctx(m), error = function(e) 8192L)
  }
  output$st_context <- renderUI({
    id <- tid(); if (is.null(id)) return(NULL)
    sg <- segs()
    if (nrow(sg) == 0) return(p(class = "small mt-2", style = "color: var(--qcoder-warn);",
      "No text matches this choice. Check that the chosen questions are marked in the chosen documents."))
    n_req <- length(qs_requests(sg, qc_piece_chars(3000, ctx_guess())))
    p(class = "small text-muted mt-2", paste0(
      "The AI will read ", format(sum(nchar(sg$text)), big.mark = ","), " characters in ", length(unique(sg$qcoder_file_name)),
      " document(s): about ", n_req, " request(s) to the model. It is also told the theme's ", nrow(material(id)), " existing sub-theme(s)."))
  })
  ready_items <- reactive({
    id <- tid()
    list("Ollama is running and a model is chosen" = h$is_ready(),
         "A theme is chosen"                       = !is.null(id),
         "The theme has a saved definition"        = !is.null(id) && nzchar(trimws(stored_def(id))),
         "There is text to read"                   = nrow(segs()) > 0)
  })
  output$st_checklist <- renderUI({
    it <- ready_items()
    tags$ul(class = "list-unstyled mb-0 mt-2", lapply(names(it), function(n) tags$li(
      if (it[[n]]) span(style = "color: var(--bs-primary);", icon("circle-check")) else span(class = "text-muted", icon("circle")), " ", n)))
  })
  observe(shinyjs::toggleState("st_run", condition = all(unlist(ready_items()))))

  # ---- read the text and ask the model, one request at a time ----
  observeEvent(input$st_run, {
    id <- tid(); if (is.null(id) || !all(unlist(ready_items()))) { showNotification("Finish the checklist first.", type = "warning"); return() }
    awake    <- qc_awake_start(input); on.exit(qc_awake_stop(awake), add = TRUE)        # no sleeping in the middle of a run
    theme    <- store$themes$theme[store$themes$theme_id == id][1]
    def      <- trimws(input$st_def %||% "")
    existing <- material(id)
    fake     <- getOption("qcoder.ask_subthemes")
    model    <- if (is.function(fake)) "test (fake model)" else input$ai_model
    ctx      <- if (is.function(fake)) 8192L else qc_num_ctx(model)
    ask      <- if (is.function(fake)) fake else function(system, user) qc_ask_ollama(system, user, model, num_ctx = ctx, schema = st_schema())
    base_n   <- nchar(st_prompt(theme, def, existing)) + 1500                  # room for the sub-themes proposed along the way
    groups   <- qs_requests(segs(), qc_piece_chars(base_n, ctx))
    got <- NULL; fails <- 0L; streak <- 0L; last_err <- ""
    withProgress(message = "Reading the text for sub-themes...", value = 0, {
      for (k in seq_along(groups)) {
        setProgress(value = (k - 1) / length(groups), detail = paste0("Request ", k, " of ", length(groups), " is with the model..."))
        ans <- tryCatch(ask(st_prompt(theme, def, existing, got), paste0("Read the text below and propose new sub-themes.\n\n", st_text_block(groups[[k]]))),
                        error = function(e) { last_err <<- conditionMessage(e); NULL })
        if (is.null(ans)) { fails <- fails + 1L; streak <- streak + 1L; if (streak >= 3L) break else next }
        streak <- 0L
        items <- if (!is.null(ans$subthemes)) ans$subthemes else ans
        new <- purrr::map_dfr(items, function(s) tibble::tibble(name = stringr::str_squish(as.character(s$name %||% "")),
                                                                definition = stringr::str_squish(as.character(s$definition %||% ""))))
        if (nrow(new) == 0) next
        new <- new[nzchar(new$name), ]
        got <- dplyr::bind_rows(got, new)
        got <- got[!duplicated(tolower(got$name)), ]
      }
    })
    if (is.null(got)) got <- tibble::tibble(name = character(), definition = character())
    if (fails > 0 && nrow(got) == 0) {
      showNotification(paste0("The AI run failed: ", last_err), type = "error", duration = 10); return()
    }
    clash <- tolower(got$name) %in% tolower(store$themes$theme)         # theme names are unique in the whole codebook
    info(paste0(if (any(clash)) paste0(sum(clash), " suggestion(s) left out because a theme with that name already exists: ", paste(got$name[clash], collapse = ", "), ". ") else "",
                if (fails > 0) paste0(fails, " of ", length(groups), " request(s) got no usable answer, so some text may not have been read.") else ""))
    got <- got[!clash, ]
    got$model <- rep(paste0("AI: ", model), nrow(got))
    sugg(got)
    showNotification(if (nrow(got) == 0) "The AI found no new sub-themes." else paste0(nrow(got), " sub-theme(s) suggested. Edit or untick any, then click 'Add to codebook'."), duration = 8)
    qc_chime(session, input)
  })

  # ---- the list: existing sub-themes (yours and the AI's) and the new suggestions ----
  existing_rows <- reactive({
    id <- tid(); if (is.null(id)) return(NULL)
    th <- store$themes; tc <- store$theme_codes
    kids <- th[!is.na(th$parent_id) & th$parent_id == id, ]
    if (nrow(kids) == 0) return(NULL)
    src <- if ("source" %in% names(kids)) dplyr::coalesce(kids$source, "") else rep("", nrow(kids))
    kids |> dplyr::mutate(src = src, human = !nzchar(src)) |> dplyr::arrange(tolower(theme))
  })

  lock_cell <- function(name, why) tags$span(
    title = why, style = "cursor: not-allowed; opacity: 0.55;",
    onclick = sprintf("Shiny.setInputValue('st_locked', {name: %s, why: %s}, {priority: 'event'})", jsonlite::toJSON(name, auto_unbox = TRUE),
                      jsonlite::toJSON(why, auto_unbox = TRUE)),
    icon("square-check"))

  output$st_list <- renderUI({
    id <- tid(); if (is.null(id)) return(p(class = "text-muted", "Choose a theme to see its sub-themes."))
    ex <- existing_rows(); ns <- sugg()
    if (is.null(ex) && (is.null(ns) || nrow(ns) == 0))
      return(tagList(p(class = "text-muted", "This theme has no sub-themes yet. Click 'Find sub-themes'."),
                     if (nzchar(info())) p(class = "small", style = "color: var(--qcoder-warn);", info())))
    rows <- list()
    if (!is.null(ex)) for (i in seq_len(nrow(ex))) {
      r <- ex[i, ]
      box <- lock_cell(r$theme, if (r$human) paste0("'", r$theme, "' is your own sub-theme. To delete it, go to the Codebook.")
                                else paste0("'", r$theme, "' is already in the codebook and may hold codes. To delete it, go to the Codebook."))
      rows[[length(rows) + 1]] <- tags$tr(style = "opacity: 0.6;",
        tags$td(box), tags$td(tags$strong(r$theme)), tags$td(r$definition),
        tags$td(class = "small", if (r$human) "You" else r$src))
    }
    if (!is.null(ns)) for (i in seq_len(nrow(ns))) rows[[length(rows) + 1]] <- tags$tr(
      tags$td(checkboxInput(paste0("st_new_", i), NULL, value = TRUE, width = "2em")),
      tags$td(textInput(paste0("st_name_", i), NULL, value = ns$name[i], width = "100%"),
              tags$span(class = "badge text-bg-secondary", "new")),
      tags$td(textAreaInput(paste0("st_defn_", i), NULL, value = ns$definition[i], rows = 3, width = "100%")),
      tags$td(class = "small", ns$model[i]))
    tagList(
      tags$table(class = "table table-sm align-middle",
        tags$thead(tags$tr(tags$th(""), tags$th("Sub-theme"), tags$th("Definition"), tags$th("Made by"))),
        tags$tbody(rows)),
      if (nzchar(info())) p(class = "small", style = "color: var(--qcoder-warn);", info()),
      p(class = "small text-muted", "Greyed-out rows are already in the codebook (they may hold codes): to delete one, go to the Codebook. New suggestions can be edited: change a name or definition, and untick any you do not want (for example when two mean the same thing, untick one and reword the other)."),
      actionButton("st_add", "Add to codebook", icon = icon("plus"), class = "btn-primary"))
  })

  observeEvent(input$st_locked, showNotification(input$st_locked$why, type = "warning", duration = 8))

  # ---- Add to codebook: add the ticked new suggestions (nothing is ever deleted here) ----
  observeEvent(input$st_add, {
    id <- tid(); req(id)
    th <- store$themes
    if (th_depth(th, id) >= 3L) { showNotification("This theme is already at the deepest level, so it cannot have sub-themes.", type = "error"); return() }
    ns  <- sugg()
    add <- if (is.null(ns) || nrow(ns) == 0) ns else ns[vapply(seq_len(nrow(ns)), function(i) !isFALSE(input[[paste0("st_new_", i)]]), logical(1)), ]
    n_add <- if (is.null(add)) 0L else nrow(add)
    if (n_add == 0) { showNotification("Nothing to add: no new sub-theme is ticked.", duration = 4); return() }
    keep_i <- which(vapply(seq_len(nrow(ns)), function(i) !isFALSE(input[[paste0("st_new_", i)]]), logical(1)))
    add$name       <- stringr::str_squish(vapply(keep_i, function(i) input[[paste0("st_name_", i)]] %||% ns$name[i], ""))      # as edited
    add$definition <- stringr::str_squish(vapply(keep_i, function(i) input[[paste0("st_defn_", i)]] %||% ns$definition[i], ""))
    if (any(!nzchar(add$name))) { showNotification("Every ticked sub-theme needs a name. Write one or untick it.", type = "warning"); return() }
    dup <- add$name[duplicated(tolower(add$name)) | tolower(add$name) %in% tolower(store$themes$theme)]
    if (length(dup) > 0) {
      showNotification(paste0("These names are already used by another theme or by another ticked sub-theme: ", paste(unique(dup), collapse = ", "),
                              ". Rename or untick them."), type = "warning", duration = 10)
      return()
    }
    if (n_add > 0) {
      first <- max(c(0L, store$themes$theme_id)) + 1L
      new <- tibble::tibble(theme_id = first + seq_len(n_add) - 1L, theme = add$name, parent_id = id,
                            created = as.character(Sys.time()), definition = add$definition, source = add$model)
      store$themes <- dplyr::bind_rows(store$themes, new)
    }
    sugg(NULL); info("")
    showNotification(paste0("Added ", n_add, " sub-theme(s) to the codebook."), duration = 6)
  })
}

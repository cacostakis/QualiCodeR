app_server <- function(input, output, session) {

#_____________________________ PAGE SET UP:  Uploads, Doc Viewer, Codebook, Themes
pages <- c(go_upload = "upload", go_step2 = "step2", go_codebook = "codebook", go_ai = "ai")
  
show_page <- function(btn) {
  nav_select("page", pages[[btn]])
  purrr::walk(names(pages), \(b) shinyjs::toggleClass(b, "active", condition = b == btn))
}
purrr::walk(names(pages), \(b) observeEvent(input[[b]], show_page(b), ignoreInit = TRUE))
shinyjs::runjs("$('#go_upload').addClass('active');")
  
#_____________________________ LOADED FILES dropdown (now in the doc viewer)
observe({
  updateSelectInput(session, "active_file", choices = store$files$qcoder_file_name)  # CHANGED
})


# _____________________________________________
# Input files
output$file_ui <- renderUI({
  fileInput(
    inputId  = "files",
    label    = "Choose file(s)",
    multiple = !input$file_type %in% c("csv_wide", "project"),
    accept   = switch(input$file_type, docx = ".docx", project = ".rds", ".csv")
  )
})

# _________________________________________________
# LOADED FILES -- transformations / storing
  
# ---- STORE: one row per document and codes -------------------------------------------
store <- reactiveValues(
  files = tibble::tibble(qcoder_file_name = character()),
  codes = tibble::tibble(
    segment_id       = integer(),
    qcoder_file_name = character(),
    char_start       = integer(),
    char_end         = integer(),
    quote            = character(),
    code             = character(),
    comment          = character(),
    created          = character(),
    coder            = character(),
    status           = character(),
    question         = character()                   # the interview question the quote falls under (kept in step by R/questions.R)
  ),
  themes         = empty_themes(),
  theme_codes    = empty_theme_codes(),
  code_defs      = empty_code_defs(),
  proposed_codes = empty_proposed(),
  ai_feedback    = empty_ai_feedback(),
  ai_runs        = empty_ai_runs(),
  questions      = empty_questions()                 # interview questionnaires (R/questions.R)
)


pending <- reactiveVal(NULL)

add_to_store <- function(new) {
  dupes <- new$qcoder_file_name[new$qcoder_file_name %in% store$files$qcoder_file_name]
  if (length(dupes) > 0) {
    showNotification(paste("Cannot upload, already loaded:", paste(dupes, collapse = ", ")),
                      type = "error")
  }
  added <- dplyr::filter(new, !qcoder_file_name %in% store$files$qcoder_file_name)
  store$files <- dplyr::bind_rows(store$files, added)
  if (nrow(added) > 0)
    showNotification(paste0(nrow(added), " file(s) uploaded"), duration = 2, type = "message")
}

safely_build <- function(expr) {
  tryCatch(expr, error = function(e) {
    showNotification(paste("Upload failed:", conditionMessage(e)), type = "error")
    NULL
  })

}

# ---- UPLOAD BUTTON ----------------------------------------------------------
observeEvent(input$upload_btn, {
  req(input$files)
  type  <- input$file_type
  files <- input$files[, c("name", "datapath")]

  # DETECT IF UPLOAD IS A PROJECT
if (type == "project") {
    if (isTRUE(dirty_srv())) {                       # unsaved work: ask before replacing it
      pending_project(files$datapath[1])
      showModal(modalDialog(
        title = "Open a different project?",
        p("Your current project has changes you have not saved to a file. Opening this one replaces it."),
        p(class = "text-muted small", "To keep them, click Cancel, then Save project, and open this file again."),
        footer = tagList(modalButton("Cancel"),
                         actionButton("confirm_open_project", "Open anyway", class = "btn-danger")),
        easyClose = TRUE))
      return()
    }
    load_project_file(files$datapath[1])
    shinyjs::reset("files")
    return()
  }
  # DETECT IF UPLOAD IS A WIDE CSV
  if (type != "csv_wide") {
    dupes <- files$name[files$name %in% store$files$qcoder_file_name]              # CHANGED
    if (length(dupes) > 0) {
      showNotification(paste("Cannot upload, already loaded:", paste(dupes, collapse = ", ")),
                        type = "error")
    }
    files <- dplyr::filter(files, !name %in% store$files$qcoder_file_name)         # CHANGED
  }
  req(nrow(files) > 0)
  
  # DETECT IF UPLOAD IS A DOCX
  if (type == "docx") {
    new <- safely_build(build_docx(files))
    if (!is.null(new)) add_to_store(new)
    shinyjs::reset("files")
    return()
  }

  cols <- files$datapath |>
    purrr::map(\(p) names(readr::read_csv(p, n_max = 0, show_col_types = FALSE))) |>
    purrr::reduce(intersect)
  cols <- cols[!startsWith(cols, "qcoder_")]

  if (length(cols) == 0) {
    showNotification("These files share no column names. Upload files with a common text column, or upload them separately.",
                      type = "error")
    shinyjs::reset("files")
    return()
  }

  pending(list(type = type, files = files))
  showModal(upload_modal(type, cols))
  shinyjs::reset("files")
})

# ---- CONFIRM BUTTON IN THE POP-UP (unchanged) -------------------------------
observeEvent(input$confirm_upload, {
  p <- pending()
  req(p)

  if (p$type == "csv_long") {
    if (is.null(input$text_col)) {
      showNotification("Choose the text column first.", type = "warning"); return()
    }
    new <- safely_build(build_csv_long(p$files, input$text_col))
  } else {
    if (is.null(input$case_col) || length(input$text_cols) == 0) {
      showNotification("Choose a case column and at least one text column.", type = "warning"); return()
    }
    if (input$case_col %in% input$text_cols) {
      showNotification("The case column can't also be a text column.", type = "error"); return()
    }
    new <- safely_build(build_csv_wide(p$files, input$case_col, input$text_cols))
  }

  if (is.null(new)) return()
  add_to_store(new)
  pending(NULL)
  removeModal()
})


#_____________________________ Droparrow 2: CODE TEXT

# Interact with the document text 
doc_text <- reactive({
  req(input$active_file)
  store$files |>
    dplyr::filter(qcoder_file_name == input$active_file) |>
    dplyr::pull(qcoder_text)
})

# Ensure there is a selected file for coding (message in text viewer if no selection)
output$doc_view <- renderText({
  validate(need(input$active_file, "Select a loaded file in the left sidebar."))
  doc_text()
})

# Output the select text
output$sel_preview <- renderText({
  sel <- input$sel
  if (is.null(sel)) return("Nothing selected.")
  paste0("Characters ", sel$start, "-", sel$end, ": ",
         substr(substr(doc_text(), sel$start, sel$end), 1, 80))
})

# Link a code to theme names (existing names are reused, new names create a theme).
# Additive: it never removes the code from themes it is already in.
add_code_to_themes <- function(code, theme_names) {
  picked <- unique(trimws(theme_names)); picked <- picked[nzchar(picked)]
  if (length(picked) == 0) return()
  themes <- store$themes; ids <- integer()
  for (nm in picked) {
    hit <- match(tolower(nm), tolower(themes$theme))
    if (is.na(hit)) {
      id <- max(c(0L, themes$theme_id)) + 1L
      themes <- dplyr::bind_rows(themes, tibble::tibble(theme_id = id, theme = nm, parent_id = NA_integer_, created = as.character(Sys.time())))
    } else id <- themes$theme_id[hit]
    ids <- c(ids, id)
  }
  store$themes <- themes
  store$theme_codes <- dplyr::bind_rows(store$theme_codes, tibble::tibble(theme_id = unique(ids), code = code)) |>
    dplyr::distinct()
}

# The theme choices in the right bar follow the themes table
observe({
  updateSelectizeInput(session, "code_themes", choices = store$themes$theme)
})


# ---- CODE BLOCKS: every code on or overlapping the text; click one to jump to its text, x deletes it ----
block_area  <- reactiveVal(NULL)   # list(start, end): the dragged text, or the clicked character
sel_seg     <- reactiveVal(NULL)   # segment_id of the block that is selected (green)
ignore_null <- reactiveVal(FALSE)  # skip one "selection cleared" that we caused ourselves
hl_del_id   <- reactiveVal(NULL)
 
segs_in_area <- reactive({
  a <- block_area()
  if (is.null(a)) return(store$codes[0, ])
  store$codes |>
    dplyr::filter(qcoder_file_name == input$active_file, char_start <= a$end, char_end >= a$start) |>
    dplyr::arrange(char_start)
})
 
select_seg <- function(id) {
  row <- store$codes[store$codes$segment_id == id, ]
  req(nrow(row) == 1)
  sel_seg(id)
  session$sendCustomMessage("hold_range", list(start = row$char_start, end = row$char_end))
}
 
observeEvent(input$hl_pos, {                 # a plain click on the text
  pos <- input$hl_pos$pos
  sel_seg(NULL)
  if (is.null(pos)) { block_area(NULL); return() }
  block_area(list(start = pos, end = pos))
  segs <- segs_in_area()
  if (nrow(segs) == 1) select_seg(segs$segment_id)       # only one code here: no second click
})
 
observeEvent(input$sel, {                    # a new drag (or a cleared selection) restarts the blocks
  s <- input$sel
  if (is.null(s)) {
    if (isTRUE(ignore_null())) { ignore_null(FALSE); return() }
    block_area(NULL); sel_seg(NULL); return()
  }
  id <- sel_seg()
  if (!is.null(id)) {                        # our own jump to a block's text: keep the blocks
    r <- store$codes[store$codes$segment_id == id, ]
    if (nrow(r) == 1 && r$char_start == s$start && r$char_end == s$end) return()
  }
  block_area(list(start = s$start, end = s$end)); sel_seg(NULL)
}, ignoreNULL = FALSE)
 
observeEvent(input$active_file, { block_area(NULL); sel_seg(NULL) })
observeEvent(input$hl_codesel, select_seg(input$hl_codesel))
 
output$focus_panel <- renderUI({
  segs <- segs_in_area(); sid <- sel_seg(); out <- list()
  if (nrow(segs) > 0) {
    blocks <- lapply(seq_len(nrow(segs)), function(i) {
      id <- segs$segment_id[i]
      q <- substr(segs$quote[i], 1, 80)
      tags$span(
        class = "badge me-1 mb-1", title = q,
        style = paste0("cursor: pointer; font-size: 0.85rem; ",
                       if (isTRUE(id == sid)) "background-color: #49ac57; color: #fff;"
                       else "background-color: var(--qcoder-badge-bg); color: var(--qcoder-badge-fg);"),
        onclick = sprintf("Shiny.setInputValue('hl_codesel', %d, {priority: 'event'})", id),
        unname(code_labels()[segs$code[i]]),
        tags$span(class = "ms-1", style = "font-weight: bold;", title = "Delete this code (its quote and comment)",
          onclick = sprintf("event.stopPropagation(); Shiny.setInputValue('hl_del', %d, {priority: 'event'})", id),
          "\u00d7"))
    })
    out <- c(out, list(div(class = "mb-2",
      tags$small(class = "text-muted", "Codes on this text (click one to jump to its text):"), tags$br(), blocks)))
  }
  if (!is.null(sid) && sid %in% segs$segment_id) {
    row <- segs[segs$segment_id == sid, ]
    out <- c(out, list(p(class = "small",
      tags$strong(paste0("Comment on '", row$code, "': ")),
      if (!is.na(row$comment) && nzchar(row$comment)) row$comment else tags$em("none"))))
  }
  tagList(out)
})
 
observeEvent(input$hl_del, {
  hl_del_id(input$hl_del)
  row <- store$codes[store$codes$segment_id == input$hl_del, ]
  req(nrow(row) == 1)
  showModal(modalDialog(
    title = paste0("Delete '", row$code, "'?"),
    "This deletes the coded quote and its comment. It cannot be undone.",
    footer = tagList(modalButton("Cancel"),
                     actionButton("confirm_hl_del", "Delete", class = "btn-danger")),
    easyClose = TRUE))
})
observeEvent(input$confirm_hl_del, {
  id <- hl_del_id(); req(id)
  was_selected <- isTRUE(sel_seg() == id)
  nm <- store$codes$code[store$codes$segment_id == id]
  store$codes <- dplyr::filter(store$codes, segment_id != id)
  removeModal()
  showNotification(paste0("'", nm[1], "' deleted."), duration = 3)
  if (was_selected) {                        # its text was held: drop the selection, keep the other blocks
    sel_seg(NULL)
    if (!is.null(input$sel)) ignore_null(TRUE)
    session$sendCustomMessage("clear_sel", list())
  }
})
 

coder_names <- reactiveVal(character())
coder_now <- function() { x <- input$coder; if (length(x) == 0) "" else tail(x, 1) }
observeEvent(input$coder, {
  if (length(input$coder) > 1)                       # one coder at a time: keep the newest pick
    updateSelectizeInput(session, "coder", selected = tail(input$coder, 1))
  if (nzchar(coder_now())) coder_names(union(coder_names(), coder_now()))
}, ignoreNULL = FALSE)
observe({
  nm <- sort(unique(c(store$codes$coder, coder_names())))
  nm <- nm[!is.na(nm) & nzchar(nm) & !startsWith(nm, "AI: ")]         # AI labels are not people you can code as
  updateSelectizeInput(session, "coder", choices = nm, selected = isolate(coder_now()))
})
  
  
# Add one code to the held selection (used by both the text box and the code buttons)
apply_code <- function(code) {
  sel <- input$sel
  if (is.null(sel)) {
    showNotification("Highlight some text in the transcript first.", type = "warning"); return()
  }
  if (!nzchar(code)) {
    showNotification("Type a code name first.", type = "warning"); return()
  }

  # check if coder username has been entered prior to new quote being added
  if (!nzchar(coder_now())) {
    showNotification("Choose or type your name under 'Coder' first.", type = "warning"); return()
  }

  this_code <- code
  overlap <- dplyr::filter(store$codes, qcoder_file_name == input$active_file,
                           code == this_code, char_start <= sel$end, char_end >= sel$start)
  if (nrow(overlap) > 0) {                       # same code on any overlapping text is not allowed
    showNotification(paste0("'", this_code, "' already covers part of this text."),
                     type = "warning", duration = 3)
    return()
  }
  
  new <- tibble::tibble(
    segment_id       = max(c(0L, store$codes$segment_id)) + 1L,
    qcoder_file_name = input$active_file,
    char_start       = as.integer(sel$start),
    char_end         = as.integer(sel$end),
    quote            = substr(doc_text(), sel$start, sel$end),   # quote comes from the stored text
    code             = code,
    comment          = trimws(input$comment),
    created          = as.character(Sys.time()),
    coder            = coder_now(),
    status           = "accepted"
  )
  store$codes <- dplyr::bind_rows(store$codes, new)
  add_code_to_themes(code, input$code_themes)
  updateSelectizeInput(session, "code_themes", selected = character(0))
  updateTextInput(session, "new_code", value = "")
  updateTextAreaInput(session, "comment", value = "")
}

observeEvent(input$add_code,  apply_code(trimws(input$new_code)))   # typed

# The list of existing codes (all files), rebuilt whenever a code is added
observe({
  updateSelectInput(session, "pick_code", choices = sort(unique(store$codes$code)))
})
observeEvent(input$pick_code_click, apply_code(input$pick_code_click))

# Observe selection of code, and if so, clear text selection
observeEvent(input$active_file, session$sendCustomMessage("clear_sel", list()))

# Remember which code or theme is open (by name, so it survives re-sorting and rebuilds)
keep_code <- reactiveVal(NULL)
keep_theme <- reactiveVal(NULL)              # a clicked theme row (its quotes are listed on the right)

# ---- GROUPED CODEBOOK TABLE: themes on top (coloured), their codes indented, ungrouped codes below ----
collapsed <- reactiveVal(character())            # themes whose codes are hidden
 
# One row per table line: kind is "theme" or "code". Order inside themes and below = code_summary()
# (most frequent first). For A-Z instead, add  |> dplyr::arrange(code)  after each  s |> dplyr::filter(...)
display_tbl <- reactive({
  s    <- code_summary()
  th   <- store$themes
  link <- store$theme_codes |>
    dplyr::inner_join(th, by = "theme_id") |>
    dplyr::select(theme, code)
  shown <- codes_shown()                                      # the quotes the filters let through
  code_rows <- function(df, parent, depth) {
    if (nrow(df) == 0) return(NULL)
    tibble::tibble(kind = "code", name = df$code, parent = parent, depth = depth,
                   n_codes = df$n_codes, n_cases = df$n_cases, themes = df$theme, coders = df$coders, statuses = df$statuses)
  }
  # one theme and everything under it: its sub-themes first (A-Z), then its own codes
  walk <- function(parent_id, depth) {
    kids <- th[if (is.na(parent_id)) is.na(th$parent_id) else (!is.na(th$parent_id) & th$parent_id == parent_id), ]
    kids <- kids[order(tolower(kids$theme)), ]
    purrr::map(seq_len(nrow(kids)), function(i) {
      id   <- kids$theme_id[i]; t <- kids$theme[i]
      # a theme's numbers: its quotes (a quote with two codes of the theme counts once) and the documents they sit in,
      # including everything in its sub-themes
      in_theme <- shown[shown$code %in% link$code[link$theme %in% c(t, th$theme[th$theme_id %in% th_descendants(th, id)])], ]
      head <- tibble::tibble(kind = "theme", name = t, parent = NA_character_, depth = depth,
                             n_codes = dplyr::n_distinct(in_theme$segment_id), n_cases = dplyr::n_distinct(in_theme$qcoder_file_name),
                             themes = "")
      if (t %in% collapsed()) return(head)                    # folded: hide everything underneath
      mine <- dplyr::filter(s, code %in% link$code[link$theme == t])
      dplyr::bind_rows(head, dplyr::bind_rows(walk(id, depth + 1L)), code_rows(mine, t, depth + 1L))
    })
  }
  loose <- code_rows(dplyr::filter(s, !code %in% link$code), NA_character_, 1L)
  dplyr::bind_rows(dplyr::bind_rows(walk(NA_integer_, 1L)), loose)
})
 
# The code in table row i (NULL for a theme row)
row_code <- function(i) {
  d <- display_tbl()
  if (length(i) == 1 && i >= 1 && i <= nrow(d) && d$kind[i] == "code") d$name[i] else NULL
}
 
# The theme in table row i (NULL for a code row)
row_theme <- function(i) {
  d <- display_tbl()
  if (length(i) == 1 && i >= 1 && i <= nrow(d) && d$kind[i] == "theme") d$name[i] else NULL
}

observeEvent(input$codebook_tbl_rows_selected, {
  keep_code(row_code(input$codebook_tbl_rows_selected))
  keep_theme(row_theme(input$codebook_tbl_rows_selected))
}, ignoreNULL = FALSE)

 
observeEvent(input$toggle_theme, {               # the arrow next to a theme
  cur <- collapsed(); x <- input$toggle_theme
  collapsed(if (x %in% cur) setdiff(cur, x) else c(cur, x))
})
 
# Left table: whole row is clickable, and the open code is re-selected after each rebuild
output$codebook_tbl <- DT::renderDT({
  d    <- display_tbl()
  k    <- isolate(keep_code())
  keep <- which(d$kind == "code" & d$name == if (is.null(k)) "" else k)[1]   # NA if nothing is open
  kt   <- isolate(keep_theme())
  if (is.na(keep)) keep <- which(d$kind == "theme" & d$name == if (is.null(kt)) "" else kt)[1]   # or the open theme
  esc  <- function(x) htmltools::htmlEscape(x, attribute = TRUE)
  pad <- paste0("<span style='display:inline-block; width:", 1.8 * (d$depth - 1), "em;'></span>")   # indent by level
  
  name_html <- dplyr::case_when(
    d$kind == "theme" ~ paste0(
      "<span style='white-space:nowrap;'>", pad, "<span class='qc-arrow' data-theme='", esc(d$name), "' style='cursor:pointer; display:inline-block; width:1.3em;'>",
      ifelse(d$name %in% collapsed(), "\u25b8", "\u25be"), "</span><strong>", esc(d$name), "</strong></span>"),
    !is.na(d$parent) ~ paste0("<span style='white-space:nowrap;'>", pad, esc(d$name),
      " <span style='opacity:0.6;'>(", esc(d$parent), ")</span></span>"),
    TRUE ~ esc(d$name))
  
  tibble::tibble(
    `Code name`         = name_html,
    `Number of quotes`  = as.character(d$n_codes),
    `Frequency by case` = as.character(d$n_cases),
    Level               = ifelse(d$kind == "theme", "Theme", "Code"),
    Theme               = esc(d$themes),
    Coder               = esc(dplyr::coalesce(d$coders, "")),
    Status              = esc(dplyr::coalesce(d$statuses, ""))
  ) |>
    DT::datatable(
      rownames  = FALSE, escape = FALSE,
      selection = list(mode = "single", selected = if (is.na(keep)) NULL else keep),
      options   = list(
        paging = FALSE, searching = FALSE, ordering = FALSE,     # ordering off: it would scramble the groups
        columnDefs = list(list(className = "dt-right", targets = c(1, 2))),
        rowCallback = DT::JS("function(row, data) { if (data[3] === 'Theme') { $('td', row).css('color', '#49ac57'); } }")
      )
    )
})

# The open code (NULL if none, or if its last quote was deleted)
selected_code <- reactive({
  k <- keep_code()
  if (!is.null(k) && k %in% code_summary()$code) k else NULL
})

# The open theme (NULL if none, or if it no longer exists)
selected_theme <- reactive({
  k <- keep_theme()
  if (!is.null(k) && k %in% store$themes$theme) k else NULL
})

# Quotes shown on the right: the open code's quotes, or, for an open theme, the quotes of all its codes
# (including codes in themes nested under it)
quote_segs <- reactive({
  sel_code <- selected_code()
  if (!is.null(sel_code)) return(dplyr::filter(codes_shown(), code == sel_code) |>
                                   dplyr::arrange(qcoder_file_name, char_start))      # by document, then in reading order
  th_name <- selected_theme(); if (is.null(th_name)) return(NULL)
  th  <- store$themes
  id  <- th$theme_id[th$theme == th_name][1]
  ids <- c(id, th_descendants(th, id))
  codes_in <- store$theme_codes$code[store$theme_codes$theme_id %in% ids]
  dplyr::filter(codes_shown(), code %in% codes_in) |>
    dplyr::arrange(code, qcoder_file_name, char_start)
})

# Display label of each code: "beta (Barriers, Trust)" if it is in themes, else just the name (appearance only)
code_labels <- reactive({
  th <- store$theme_codes |>
    dplyr::inner_join(store$themes, by = "theme_id") |>
    dplyr::group_by(code) |>
    dplyr::summarise(themes = paste(sort(theme), collapse = ", "), .groups = "drop")
  all_codes <- unique(store$codes$code)
  lab <- stats::setNames(all_codes, all_codes)
  hit <- match(th$code, all_codes)
  lab[hit[!is.na(hit)]] <- paste0(th$code[!is.na(hit)], " (", th$themes[!is.na(hit)], ")")
  lab
})


# Send this file's coded segments to the browser to paint (IPA green, darker where codes overlap)
observe({
  req(input$active_file)
  segs <- dplyr::filter(store$codes, qcoder_file_name == input$active_file)
  session$sendCustomMessage("paint_codes", list(
    id    = as.list(segs$segment_id),
   code  = as.list(segs$code),
   label = as.list(unname(code_labels()[segs$code])),
   status = as.list(segs$status),                      # "accepted" or "unreviewed" (painted in another colour)
   start = as.list(segs$char_start),
   end   = as.list(segs$char_end)
  ))
})


#_____________________________ Droparrow 3: CODE BOOK

# ---- CODEBOOK FILTERS: which quotes the Codebook counts and lists. An empty filter box = everything ----
coder_label <- function(x) as.character(ifelse(is.na(x) | x == "", "(no coder recorded)", x))   # as.character: works on an empty table too

codes_shown <- reactive({
  d <- store$codes
  if (length(input$cb_status) > 0) d <- d[d$status %in% input$cb_status, ]
  if (length(input$cb_coder)  > 0) d <- d[coder_label(d$coder) %in% input$cb_coder, ]
  if (length(input$cb_doc)    > 0) d <- d[d$qcoder_file_name %in% input$cb_doc, ]
  if (length(input$cb_question) > 0 && "question" %in% names(d)) d <- d[d$question %in% input$cb_question, ]
  if (nzchar(cb_term())) {                           # the word or phrase is in the code name or in the quote (capitals ignored)
    has <- function(x) stringr::str_detect(tolower(x), stringr::fixed(tolower(cb_term())))
    d <- d[has(d$code) | has(d$quote), ]
  }
  if (isTRUE(input$cb_comment)) d <- d[!is.na(d$comment) & nzchar(trimws(d$comment)), ]
  d
})
cb_term <- reactive(trimws(if (is.null(input$cb_search)) "" else input$cb_search))

observe({                                            # the question choices: every question that has at least one quote
  qs   <- sort(unique(store$codes$question))
  keep <- isolate(input$cb_question)
  updateSelectizeInput(session, "cb_question", choices = qs, selected = keep[keep %in% qs])
})

observe({                                            # the document choices follow the loaded files
  keep <- isolate(input$cb_doc)
  updateSelectizeInput(session, "cb_doc", choices = store$files$qcoder_file_name,
                       selected = keep[keep %in% store$files$qcoder_file_name])
})

observe({                                            # the coder choices follow the code table: people first, then AI runs
  who    <- sort(unique(coder_label(store$codes$coder)))
  is_ai  <- startsWith(who, "AI: ")
  groups <- list(People = as.list(who[!is_ai]), AI = as.list(who[is_ai]))
  keep   <- isolate(input$cb_coder)
  updateSelectizeInput(session, "cb_coder", choices = groups[lengths(groups) > 0], selected = keep[keep %in% who])
})

output$cb_filter_note <- renderUI({
  # one line beside the Filters button: which filters are on, how many quotes are left, and a way to clear them
  on <- c(
    if (length(input$cb_coder)  > 0) paste0("Coder: ", paste(sub(" \\| .*$", "", input$cb_coder), collapse = ", ")),
    if (length(input$cb_status) > 0) paste0("Status: ", paste(input$cb_status, collapse = ", ")),
    if (length(input$cb_doc)    > 0) paste0("Document: ", if (length(input$cb_doc) > 2) paste(length(input$cb_doc), "chosen")
                                                          else paste(input$cb_doc, collapse = ", ")),
    if (length(input$cb_question) > 0) paste0("Question: ", if (length(input$cb_question) > 2) paste(length(input$cb_question), "chosen")
                                                              else paste(input$cb_question, collapse = ", ")),
    if (nzchar(cb_term()))           paste0("Search: \"", cb_term(), "\""),
    if (isTRUE(input$cb_comment))    "With a comment")
  if (length(on) == 0) return(span(class = "small text-muted", "No filter: all quotes are counted."))
  span(class = "small", style = "color: var(--qcoder-warn);",
       paste0(paste(on, collapse = "  |  "), "  -  showing ", nrow(codes_shown()), " of ", nrow(store$codes), " quotes. "),
       actionLink("cb_clear", "Clear filters"))
})

observeEvent(input$cb_clear, {
  updateSelectizeInput(session, "cb_coder",  selected = character(0))
  updateSelectizeInput(session, "cb_status", selected = character(0))
  updateSelectizeInput(session, "cb_doc",    selected = character(0))
  updateSelectizeInput(session, "cb_question", selected = character(0))
  updateTextInput(session, "cb_search", value = "")
  updateCheckboxInput(session, "cb_comment", value = FALSE)
})

# One row per code: counts plus a list-column of every quote (tidyverse: group_by + summarise)
code_summary <- reactive({
  theme_lookup <- store$theme_codes |>
    dplyr::inner_join(store$themes, by = "theme_id") |>
    dplyr::group_by(code) |>
    dplyr::summarise(theme = paste(sort(theme), collapse = ", "), .groups = "drop")

  codes_shown() |>
    dplyr::group_by(code) |>
    dplyr::summarise(
      n_codes = dplyr::n(),
      coders   = paste(sort(unique(sub(" \\| .*$", "", coder_label(coder)))), collapse = ", "),   # who coded it ("AI: model" for AI runs)
      statuses = { t <- table(status); paste0(names(t), " (", t, ")", collapse = ", ") },          # e.g. "accepted (3), unreviewed (5)"
      n_cases = dplyr::n_distinct(qcoder_file_name),
      quotes  = list(quote),
      .groups = "drop"
    ) |>
    dplyr::left_join(theme_lookup, by = "code") |>
    dplyr::mutate(theme = dplyr::coalesce(theme, ""), level = "Basic code") |>
    dplyr::arrange(dplyr::desc(n_codes), code)
})



# Right panel: the quotes for the clicked row

# Card header: "{code} quotes:"
output$quotes_header <- renderText({
  sel_code <- selected_code()
  th_name  <- selected_theme()
  if (!is.null(sel_code)) paste0("Quotes from code '", sel_code, "'")
  else if (!is.null(th_name)) paste0("Quotes from theme '", th_name, "'")
  else "Quotes"})


# Checkbox list: one entry per coded segment of the clicked code
# ---- DEFINITIONS: shown above the quotes of the open code or theme ------------
def_target <- reactive({
  if (!is.null(selected_code())) list(kind = "code", name = selected_code())
  else if (!is.null(selected_theme())) list(kind = "theme", name = selected_theme())
})

def_now <- function(t) {
  x <- if (t$kind == "code") store$code_defs$definition[store$code_defs$code == t$name]
       else store$themes$definition[store$themes$theme == t$name]
  x <- x[!is.na(x)]
  if (length(x) == 0) "" else x[1]
}

output$definition_box <- renderUI({
  t <- def_target(); if (is.null(t)) return(NULL)
  txt <- def_now(t)
  div(class = "border rounded p-2 mb-2",
    div(class = "d-flex justify-content-between align-items-center",
      strong(class = "small text-muted", "Definition"),
      actionButton("edit_def", NULL, icon = icon("pen"), title = "Edit definition", class = "btn-sm")),
    if (nzchar(txt)) p(class = "mb-0", style = "white-space: pre-wrap;", txt)
    else p(class = "mb-0 text-muted", "No definition yet."))
})

observeEvent(input$edit_def, {
  t <- def_target(); req(t)
  showModal(modalDialog(
    title = paste0("Definition of ", t$kind, " '", t$name, "'"),
    textAreaInput("def_text", NULL, value = def_now(t), rows = 6, width = "100%",
                  placeholder = "Enter a working definition"),
    footer = tagList(modalButton("Cancel"),
                     actionButton("save_def", "Save", class = "btn-primary")),
    easyClose = TRUE))
})

observeEvent(input$save_def, {
  t <- def_target(); req(t)
  txt <- trimws(input$def_text)
  if (t$kind == "code") {
    defs <- dplyr::filter(store$code_defs, code != t$name)
    store$code_defs <- if (nzchar(txt)) dplyr::bind_rows(defs, tibble::tibble(code = t$name, definition = txt)) else defs
  } else {
    store$themes$definition[store$themes$theme == t$name] <- txt
  }
  removeModal()
})


# Checkbox list: one entry per coded segment of the open code or theme
output$quote_list <- renderUI({
  segs <- quote_segs()
  if (is.null(segs)) return(p(class = "text-muted", "Click a code or theme to see its quoted segments."))
  if (nrow(segs) == 0) return(p(class = "text-muted", "No quotes yet."))
  by_theme <- is.null(selected_code())
  tagList(
    tags$style(HTML("
      .qcoder-quotes { font-size: 0.85rem; }
      .qcoder-quotes .q-coder { color: var(--bs-primary); }
      .qcoder-quotes .checkbox { margin: 0; padding: 5px 0; border-bottom: 1px solid var(--bs-border-color); }
      .qcoder-quotes .checkbox label { display: flex; align-items: flex-start; gap: 8px; width: 100%; margin: 0; }
      .qcoder-quotes .checkbox label > span { display: flex; flex: 1; justify-content: space-between; gap: 12px; }
      .qcoder-quotes .q-text { flex: 1; white-space: pre-wrap; }
      .qcoder-quotes .q-file { flex: 0 1 38%; color: var(--bs-secondary-color); font-size: 0.78rem; overflow-wrap: anywhere; text-align: right; }
    ")),
    div(
      class = "qcoder-quotes",
      checkboxGroupInput(
        "quote_ids", label = NULL, width = "100%",
        choiceValues = segs$segment_id,
        choiceNames  = lapply(seq_len(nrow(segs)), \(i) tagList(
          span(class = "q-text", segs$quote[i]),
          span(class = "q-file",
               if (by_theme) tagList(tags$strong(segs$code[i]), br()),
               segs$qcoder_file_name[i],
               if ("question" %in% names(segs) && !is.na(segs$question[i]) && segs$question[i] != qs_none_label)
                 paste0(" | ", sub("^.* Q", "Q", segs$question[i])),                # e.g. "teacher_1.docx | Q2"
               if (!identical(segs$status[i], "accepted"))
                 tagList(br(), span(style = "color: var(--qcoder-warn); font-weight: bold;", segs$status[i])),
               if (!is.na(segs$coder[i]) && nzchar(segs$coder[i]))
                 tagList(br(), span(class = "q-coder", icon("user"), " ", segs$coder[i])))
        ))
      )
    )
  )
})

#_______  SIDE BAR WITH QUOTES ______
# Buttons: placeholders until each action is built
# Ids of the quotes checked when a button was clicked (popups act on these)
action_ids <- reactiveVal(integer())

# ---- DELETE ----------------------------------------------------------------
observeEvent(input$q_delete, {
  ids <- as.integer(input$quote_ids)
  if (length(ids) == 0) {
    showNotification("Check at least one quote first.", type = "warning"); return()
  }
  action_ids(ids)
  showModal(modalDialog(
    title  = "Delete quotes",
    paste0("Are you sure you want to delete ", length(ids),
           if (length(ids) == 1) " quote?" else " quotes?"),
    footer = tagList(modalButton("Cancel"),
                     actionButton("confirm_delete", "Delete", class = "btn-danger")),
    easyClose = TRUE
  ))
})

observeEvent(input$confirm_delete, {
  ids <- action_ids()
  store$codes <- dplyr::filter(store$codes, !segment_id %in% ids)
  removeModal()
  showNotification(paste("Deleted", length(ids), "quote(s)."))
})

# ---- ADD COMMENT -----------------------------------------------------------
observeEvent(input$q_comment, {
  ids <- as.integer(input$quote_ids)
  if (length(ids) == 0) {
    showNotification("Check at least one quote first.", type = "warning"); return()
  }
  action_ids(ids)

  if (length(ids) == 1) {
    # one quote: show its existing comment, edit or add to it
    current <- store$codes$comment[store$codes$segment_id == ids][1]
    if (is.na(current)) current <- ""
    hint <- NULL
  } else {
    # several quotes: box starts empty, new text is ADDED after each quote's existing comment
    current <- ""
    hint <- p(class = "text-muted",
              paste("The text you type will be added after the existing comment on each of the",
                    length(ids), "checked quotes."))
  }

  showModal(modalDialog(
    title = "Add comment",
    hint,
    textAreaInput("comment_text", NULL, value = current, rows = 4, width = "100%"),
    footer = tagList(modalButton("Cancel"),
                     actionButton("confirm_comment", "Save comment", class = "btn-primary")),
    easyClose = TRUE
  ))
})

observeEvent(input$confirm_comment, {
  ids <- action_ids()
  txt <- trimws(input$comment_text)

  if (length(ids) > 1 && !nzchar(txt)) { removeModal(); return() }   # nothing to add

  store$codes <- dplyr::mutate(
    store$codes,
    comment = dplyr::case_when(
      !segment_id %in% ids               ~ comment,                          # not selected: untouched
      length(ids) == 1                   ~ txt,                              # single: box holds old + new
      is.na(comment) | comment == ""     ~ txt,                              # several, no old comment
      TRUE                               ~ paste(comment, txt, sep = "\n")   # several: append
    )
  )
  removeModal()
  showNotification(paste("Comment saved on", length(ids), "quote(s)."))
})

  # ---- CHANGE CODER ----------------------------------------------------------
observeEvent(input$q_coder, {
  ids <- as.integer(input$quote_ids)
  if (length(ids) == 0) {
    showNotification("Check at least one quote first.", type = "warning"); return()
  }
  action_ids(ids)
  now <- unique(store$codes$coder[store$codes$segment_id %in% ids])
  now <- if (length(now) == 1 && !is.na(now) && nzchar(now)) now else character(0)
  nm  <- sort(unique(c(store$codes$coder, coder_names())))
  nm  <- nm[!is.na(nm) & nzchar(nm)]
  showModal(modalDialog(
    title = "Change coder",
    p(class = "text-muted", paste("Sets the coder on the", length(ids), "checked quote(s).")),
    selectizeInput("coder_new", NULL, choices = nm, selected = now, multiple = TRUE, width = "100%",
                   options = list(create = TRUE, plugins = list("remove_button"),
                                  placeholder = "Select or type a name")),
    footer = tagList(modalButton("Cancel"),
                     actionButton("confirm_coder", "Save coder", class = "btn-primary")),
    easyClose = TRUE
  ))
})

observeEvent(input$confirm_coder, {
  ids <- action_ids()
  nm  <- trimws(if (length(input$coder_new) == 0) "" else tail(input$coder_new, 1))
  if (!nzchar(nm)) { showNotification("Choose or type a name first.", type = "warning"); return() }
  store$codes <- dplyr::mutate(store$codes, coder = dplyr::if_else(segment_id %in% ids, nm, coder))
  coder_names(union(coder_names(), nm))
  removeModal()
  showNotification(paste("Coder set on", length(ids), "quote(s)."))
})
  
# ---- SEE CASE: the quote in context (100 words either side) -----------------
observeEvent(input$q_context, {
  ids <- as.integer(input$quote_ids)
  if (length(ids) != 1) {
    showNotification("Check exactly one quote to see it in context.", type = "warning"); return()
  }
  row  <- dplyr::filter(store$codes, segment_id == ids)
  full <- store$files |>
    dplyr::filter(qcoder_file_name == row$qcoder_file_name) |>
    dplyr::pull(qcoder_text)
  ctx <- context_parts(full, row$char_start, row$char_end, n_words = 100)

  # built as one HTML string so no stray spaces appear (the box keeps line breaks)
  body <- HTML(paste0(
    "<div style='white-space: pre-wrap; line-height: 1.7;'>",
    if (ctx$cut_before) "\u2026 " else "",
    htmltools::htmlEscape(ctx$before),
    "<mark style='background-color: rgba(73, 172, 87, 0.35); padding: 0 2px;'>",
    htmltools::htmlEscape(ctx$quote), "</mark>",
    htmltools::htmlEscape(ctx$after),
    if (ctx$cut_after) " \u2026" else "",
    "</div>"
  ))
  showModal(modalDialog(
    title = paste0(row$code, " | ", row$qcoder_file_name),
    body, size = "l", easyClose = TRUE,
    footer = tagList(actionButton("q_goto", "Go to text", icon = icon("arrow-right"), class = "btn-primary"),
                     modalButton("Close"))
  ))
  goto_id(ids)
})

# "Go to text": open the document viewer on this quote's document, highlight the quote and scroll to it
goto_id <- reactiveVal(NULL)
observeEvent(input$q_goto, {
  id  <- goto_id(); req(id)
  row <- store$codes[store$codes$segment_id == id, ]; req(nrow(row) == 1)
  txt <- store$files$qcoder_text[store$files$qcoder_file_name == row$qcoder_file_name][1]
  removeModal()
  show_page("go_step2")
  updateSelectInput(session, "active_file", selected = row$qcoder_file_name)
  session$sendCustomMessage("goto_quote", list(id = row$segment_id, start = row$char_start, end = row$char_end,
                                               n = nchar(txt)))
})





# ---- ADD A CODE TO AN EXISTING THEME -----------------------------------------------------------
# Acts on the code open in the table (the row you clicked)
selected_or_warn <- function() {
  code <- selected_code()
  if (is.null(code) && is.null(selected_theme()))
    showNotification("Click a code or theme in the table first.", type = "warning")
  code
}

# ---- EDIT THEMES of the open code: blocks with an x; Enter or Save applies ----
observeEvent(input$t_theme, {
  code <- selected_or_warn(); req(code)
  current <- store$themes$theme[store$themes$theme_id %in% store$theme_codes$theme_id[store$theme_codes$code == code]]
  showModal(modalDialog(
    title = paste0("Themes for '", code, "'"),
    selectizeInput("theme_pick", NULL, width = "100%",
      choices = store$themes$theme, selected = current, multiple = TRUE,
      options = list(create = TRUE, plugins = list("remove_button"),
                     placeholder = "Click to choose a theme, or type a new one")),
    p(class = "text-muted small", "Click \u00d7 on a block to remove it. Enter saves."),
    footer = tagList(modalButton("Cancel"),
                     actionButton("confirm_theme_edit", "Save", class = "btn-primary")),
    easyClose = TRUE))
})


observeEvent(input$confirm_theme_edit, {
  this_code <- selected_code(); req(this_code)
  picked <- unique(trimws(input$theme_pick)); picked <- picked[nzchar(picked)]
  themes <- store$themes; ids <- integer()
  for (nm in picked) {
    hit <- match(tolower(nm), tolower(themes$theme))
    if (is.na(hit)) {
      id <- max(c(0L, themes$theme_id)) + 1L
      themes <- dplyr::bind_rows(themes, tibble::tibble(theme_id = id, theme = nm, parent_id = NA_integer_, created = as.character(Sys.time())))
    } else id <- themes$theme_id[hit]
    ids <- c(ids, id)
  }
  ids <- unique(ids)
  store$themes <- themes
  store$theme_codes <- store$theme_codes |>
    dplyr::filter(code != this_code) |>
    dplyr::bind_rows(tibble::tibble(theme_id = ids, code = rep(this_code, length(ids))))
  removeModal()
  showNotification(if (length(ids) == 0) paste0("'", this_code, "' is no longer in any theme.")
    else paste0("Themes for '", this_code, "': ", paste(themes$theme[match(ids, themes$theme_id)], collapse = ", ")))
})


# ---- MERGE: click Merge, then click the code to merge INTO -----------------------
merge_from <- reactiveVal(NULL)   # the code being merged away (set by the Merge button)
merge_to   <- reactiveVal(NULL)   # the code it is merged into (set by the second click)

observeEvent(input$t_merge, {
  code <- selected_or_warn(); req(code)
  merge_from(code)
  showNotification(
    ui = tagList(paste0("Merging '", code, "'. Now click the code to merge it into. "),
                 actionLink("merge_cancel", "Cancel")),
    duration = NULL, id = "merge_msg", type = "message"
  )
})

observeEvent(input$merge_cancel, {
  merge_from(NULL)
  removeNotification("merge_msg")
})

observeEvent(input$codebook_tbl_rows_selected, {        # the second click
  from <- merge_from(); req(from)
  into <- row_code(input$codebook_tbl_rows_selected); req(into)     # a theme row does nothing

  if (identical(into, from)) return()
  merge_to(into)
  showModal(modalDialog(
    title = "Merge codes",
    paste0("Merge '", from, "' into '", into, "'? Every quote coded '", from, "' will be coded '",
           into, " [merged]', and '", from, "' will be removed. Overlapping quotes are combined."),
    p(strong("This cannot be undone."),
      " The quotes cannot be moved back into the original codes afterwards."),
    footer = tagList(modalButton("Cancel"),
                     actionButton("confirm_merge", "Merge", class = "btn-primary"))
  ))
})

observeEvent(input$confirm_merge, {
  from <- merge_from(); into <- merge_to(); req(from, into)

  # tag the kept code (but don't add the tag twice)
  new_name <- if (grepl(" \\[merged\\]$", into)) into else paste0(into, " [merged]")

  codes <- dplyr::mutate(store$codes,
                         code = dplyr::if_else(code %in% c(from, into), new_name, code))
  store$codes <- merge_overlaps(codes, store$files, new_name)
  store$theme_codes <- store$theme_codes |>               # themes carry over to the merged code
    dplyr::mutate(code = dplyr::if_else(code %in% c(from, into), new_name, code)) |>
    dplyr::distinct()

    defs   <- store$code_defs                               # keep one definition: the kept code's, else the other's
  d_keep <- c(defs$definition[defs$code == into], defs$definition[defs$code == from])
  d_keep <- d_keep[!is.na(d_keep) & nzchar(d_keep)]
  store$code_defs <- dplyr::filter(defs, !code %in% c(from, into))
  if (length(d_keep) > 0)
    store$code_defs <- dplyr::bind_rows(store$code_defs, tibble::tibble(code = new_name, definition = d_keep[1]))

  keep_code(new_name); merge_from(NULL); merge_to(NULL)
  removeNotification("merge_msg"); removeModal()
  showNotification(paste0("'", from, "' and '", into, "' merged into '", new_name, "'."))
})


# ---- RENAME ------------------------------------------------------------------
observeEvent(input$t_rename, {
  code <- selected_or_warn(); req(code)
  showModal(modalDialog(
    title = "Rename code",
    textInput("rename_to", NULL, value = code),             # current name shown for editing
    footer = tagList(modalButton("Cancel"),
                     actionButton("confirm_rename", "Rename", class = "btn-primary")),
    easyClose = TRUE
  ))
})

observeEvent(input$confirm_rename, {
  old      <- selected_code(); req(old)
  new_name <- trimws(input$rename_to)

  if (!nzchar(new_name)) {
    showNotification("The code name can't be empty.", type = "warning"); return()
  }
  if (identical(new_name, old)) { removeModal(); return() }       # nothing changed

  others <- setdiff(unique(store$codes$code), old)
  if (tolower(new_name) %in% tolower(others)) {
    showNotification(paste0("A code called '", new_name, "' already exists. Use Merge to combine them."),
                     type = "error"); return()
  }

  store$codes       <- dplyr::mutate(store$codes,       code = dplyr::if_else(code == old, new_name, code))
  store$theme_codes <- dplyr::mutate(store$theme_codes, code = dplyr::if_else(code == old, new_name, code))
  store$code_defs   <- dplyr::mutate(store$code_defs,   code = dplyr::if_else(code == old, new_name, code))
  keep_code(new_name)
  removeModal()
  showNotification(paste0("Renamed '", old, "' to '", new_name, "'."))
})
  

  #_____________________________ THEME ACTIONS IN THE CODEBOOK (same buttons as for codes)

theme_id_of <- function(name) store$themes$theme_id[store$themes$theme == name][1]

# "(top level)" plus the given themes, shown as paths such as "Emotion > Positive"
parent_choices <- function(ids) {
  th <- store$themes
  c("(top level)" = "0",
    stats::setNames(as.character(ids), vapply(ids, function(p) th_path(th, p), character(1))))
}

# ---- ADD THEME ----
observeEvent(input$t_addtheme, {
  th    <- store$themes
  ok    <- th$theme_id[vapply(th$theme_id, function(p) th_depth(th, p) < 3L, logical(1))]   # room for one more level
  sel   <- selected_theme()
  start <- if (!is.null(sel) && theme_id_of(sel) %in% ok) as.character(theme_id_of(sel)) else "0"
  showModal(modalDialog(
    title = "Add theme",
    textInput("new_theme_name", "Theme name"),
    selectInput("new_theme_parent", "Under", choices = parent_choices(ok), selected = start),
    footer = tagList(modalButton("Cancel"), actionButton("confirm_addtheme", "Add", class = "btn-primary")),
    easyClose = TRUE))
})
observeEvent(input$confirm_addtheme, {
  nm <- trimws(input$new_theme_name); if (!th_name_ok(nm)) return()
  parent <- as.integer(input$new_theme_parent); if (parent == 0L) parent <- NA_integer_
  id <- max(c(0L, store$themes$theme_id)) + 1L
  store$themes <- dplyr::bind_rows(store$themes,
    tibble::tibble(theme_id = id, theme = nm, parent_id = parent,
                   created = as.character(Sys.time()), definition = ""))
  keep_code(NULL); keep_theme(nm)
  removeModal()
  showNotification(paste0("Theme '", nm, "' added."), duration = 3)
})

# ---- MOVE UNDER (a theme row; for a code row the existing themes box opens instead) ----
observeEvent(input$t_theme, {
  nm <- selected_theme(); req(nm, is.null(selected_code()))
  th <- store$themes; id <- theme_id_of(nm)
  cur <- th$parent_id[th$theme_id == id]
  showModal(modalDialog(
    title = paste0("Move '", nm, "' under"),
    selectInput("move_theme_to", NULL, choices = parent_choices(th_valid_parents(th, id)),
                selected = if (is.na(cur)) "0" else as.character(cur)),
    p(class = "text-muted small", "Themes go up to 3 levels deep."),
    footer = tagList(modalButton("Cancel"), actionButton("confirm_move_theme", "Move", class = "btn-primary")),
    easyClose = TRUE))
})
observeEvent(input$confirm_move_theme, {
  nm <- selected_theme(); req(nm); id <- theme_id_of(nm)
  to <- as.integer(input$move_theme_to); if (to == 0L) to <- NA_integer_
  if (!is.na(to) && !to %in% th_valid_parents(store$themes, id)) {
    showNotification("That move would create a loop or go deeper than 3 levels.", type = "warning"); return()
  }
  store$themes$parent_id[store$themes$theme_id == id] <- to
  removeModal()
  showNotification("Theme moved.", duration = 3)
})

# ---- RENAME (a theme row) ----
observeEvent(input$t_rename, {
  nm <- selected_theme(); req(nm)
  showModal(modalDialog(
    title = "Rename theme",
    textInput("rename_theme_to", NULL, value = nm),
    footer = tagList(modalButton("Cancel"), actionButton("confirm_rename_theme", "Rename", class = "btn-primary")),
    easyClose = TRUE))
})
observeEvent(input$confirm_rename_theme, {
  old <- selected_theme(); req(old); id <- theme_id_of(old)
  new_name <- trimws(input$rename_theme_to)
  if (identical(new_name, old)) { removeModal(); return() }
  if (!th_name_ok(new_name, except = id)) return()
  store$themes$theme[store$themes$theme_id == id] <- new_name
  collapsed(replace(collapsed(), collapsed() == old, new_name))      # keep its folded state
  keep_theme(new_name)
  removeModal()
  showNotification(paste0("Renamed to '", new_name, "'."), duration = 3)
})

# ---- MERGE (a theme row): click Merge, then click the theme to merge INTO ----
merge_theme_from <- reactiveVal(NULL)
merge_theme_to   <- reactiveVal(NULL)

observeEvent(input$t_merge, {
  nm <- selected_theme(); req(nm)
  merge_theme_from(nm)
  showNotification(
    ui = tagList(paste0("Merging theme '", nm, "'. Now click the theme to merge it into. "),
                 actionLink("merge_theme_cancel", "Cancel")),
    duration = NULL, id = "merge_msg", type = "message")
})
observeEvent(input$merge_theme_cancel, {
  merge_theme_from(NULL)
  removeNotification("merge_msg")
})
observeEvent(input$codebook_tbl_rows_selected, {                      # the second click (a theme row)
  from <- merge_theme_from(); req(from)
  into <- row_theme(input$codebook_tbl_rows_selected); req(into)
  if (identical(into, from)) return()
  th <- store$themes; fid <- theme_id_of(from); tid <- theme_id_of(into)
  kids <- th$theme_id[!is.na(th$parent_id) & th$parent_id == fid]
  if (tid %in% th_descendants(th, fid)) {
    showNotification("A theme can't be merged into one of its own sub-themes.", type = "warning"); return()
  }
  if (any(vapply(kids, function(k) th_depth(th, tid) + 1L + th_height(th, k) > 3L, logical(1)))) {
    showNotification("That merge would put sub-themes deeper than 3 levels.", type = "warning"); return()
  }
  merge_theme_to(into)
  showModal(modalDialog(
    title = "Merge themes",
    p(paste0("Merge '", from, "' into '", into, "'? Its ", length(kids), " sub-theme(s) and ",
             sum(store$theme_codes$theme_id == fid), " code(s) move under '", into, "', and '", from, "' is removed.")),
    p(strong("This cannot be undone.")),
    footer = tagList(modalButton("Cancel"), actionButton("confirm_merge_theme", "Merge", class = "btn-primary"))))
})
observeEvent(input$confirm_merge_theme, {
  from <- merge_theme_from(); into <- merge_theme_to(); req(from, into)
  th <- store$themes; fid <- theme_id_of(from); tid <- theme_id_of(into)
  th$parent_id[!is.na(th$parent_id) & th$parent_id == fid] <- tid      # sub-themes move under the kept theme
  d_keep <- c(th$definition[th$theme_id == tid], th$definition[th$theme_id == fid])
  d_keep <- d_keep[!is.na(d_keep) & nzchar(d_keep)]                    # keep one definition: the kept theme's, else the other's
  th$definition[th$theme_id == tid] <- if (length(d_keep) > 0) d_keep[1] else ""
  store$themes      <- dplyr::filter(th, theme_id != fid)
  store$theme_codes <- store$theme_codes |>
    dplyr::mutate(theme_id = dplyr::if_else(theme_id == fid, tid, theme_id)) |>
    dplyr::distinct()
  keep_theme(into); merge_theme_from(NULL); merge_theme_to(NULL)
  removeNotification("merge_msg"); removeModal()
  showNotification(paste0("'", from, "' merged into '", into, "'."))
})

# ---- DELETE (a theme row): sub-themes move up one level; codes and quotes are kept ----
observeEvent(input$t_delete, {
  nm <- selected_theme(); req(nm)
  th <- store$themes; id <- theme_id_of(nm)
  up_id   <- th$parent_id[th$theme_id == id]
  n_sub   <- sum(!is.na(th$parent_id) & th$parent_id == id)
  n_codes <- sum(store$theme_codes$theme_id == id)
  where   <- if (is.na(up_id)) "the top level" else paste0("'", th$theme[th$theme_id == up_id], "'")
  showModal(modalDialog(
    title = paste0("Delete theme '", nm, "'?"),
    p("Its ", strong(n_sub), " sub-theme(s) will move up to ", where, ". Its ", strong(n_codes),
      " code(s) and all their quotes are kept; they just leave this theme."),
    p(strong("This cannot be undone.")),
    footer = tagList(modalButton("Cancel"), actionButton("confirm_delete_theme", "Delete theme", class = "btn-danger")),
    easyClose = TRUE))
})
observeEvent(input$confirm_delete_theme, {
  nm <- selected_theme(); req(nm); id <- theme_id_of(nm)
  th <- store$themes
  up <- th$parent_id[th$theme_id == id]
  th$parent_id[!is.na(th$parent_id) & th$parent_id == id] <- up
  store$themes      <- dplyr::filter(th, theme_id != id)
  store$theme_codes <- dplyr::filter(store$theme_codes, theme_id != id)
  keep_theme(NULL)
  removeModal()
  showNotification("Theme deleted.", duration = 3)
})
  



#_________________________________________ Saving project functionality


# Observe the button to save
observeEvent(input$load_project, {
  proj <- readRDS(input$load_project$datapath)
  if (!all(c("files", "codes") %in% names(proj))) {
    showNotification("That doesn't look like a qcoder project file.", type = "error")
    return()
  }
  store$files <- proj$files
  store$codes <- proj$codes
})

# Save: the browser asks which FOLDER to save in (see JavaScript). R hands over the project file
# (project.rds) plus readable .csv copies of every table (see R/export.R), and the same as one .zip
# for browsers that cannot write into a folder.
observeEvent(input$save_request, {
  dir <- tryCatch(qc_write_project_folder(c(list(version = 6), project_snapshot())),
                  error = function(e) { showNotification(paste("Save failed:", conditionMessage(e)), type = "error", duration = 10); NULL })
  req(dir)
  on.exit(unlink(dirname(dir), recursive = TRUE))
  enc   <- function(p) jsonlite::base64_enc(readBin(p, "raw", file.info(p)$size))
  files <- list.files(dir, full.names = TRUE)
  session$sendCustomMessage("save_data", list(
    files    = lapply(files, function(p) list(name = basename(p), b64 = enc(p))),
    zip      = enc(qc_zip_project_folder(dir)),
    zip_name = paste0("qcoder_project_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".zip")))
})
observeEvent(input$save_done, {
  d <- input$save_done
  # Only NOW is the project counted as saved: the browser has confirmed that the files were written.
  # (Before, it was counted as saved as soon as R had sent the data, even if writing then failed.)
  dirty_srv(FALSE)
  session$sendCustomMessage("dirty", list(on = FALSE))
  showNotification(
    if (identical(d$how, "folder")) paste0("Project saved in the folder '", d$where, "': project.rds and ", d$n - 1, " readable copies.")
    else paste0("Project downloaded as ", d$where, ". Unzip it; to continue later, open the project.rds inside."),
    duration = 6)
})

#_____________________________ AUTOSAVE in the browser + UNSAVED-CHANGES warning
 
  project_snapshot <- reactive({
  list(files = store$files, codes = store$codes, themes = store$themes, theme_codes = store$theme_codes,
       code_defs = store$code_defs, proposed_codes = store$proposed_codes,
       ai_feedback = store$ai_feedback, ai_runs = store$ai_runs, questions = store$questions)
})
 
# any change since the last Save project -> the browser warns before closing the tab
# "dirty" = changes since the last Save project or file opening. The browser warns before closing the
# tab, and we ask before opening a different project.
dirty_srv       <- reactiveVal(FALSE)
just_loaded     <- reactiveVal(FALSE)       # a project was just opened from a file: that is not a change
pending_project <- reactiveVal(NULL)

observeEvent(project_snapshot(), {
  if (isTRUE(just_loaded())) { just_loaded(FALSE); dirty_srv(FALSE) } else dirty_srv(TRUE)
  session$sendCustomMessage("dirty", list(on = dirty_srv()))
}, ignoreInit = TRUE)

# open a project file: replaces everything currently loaded
load_project_file <- function(path) {
  proj <- tryCatch(read_qcoder_project(path),
    error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
  req(proj)
  new <- list(files = proj$files, codes = proj$codes,
              themes      = if (is.null(proj$themes))      empty_themes()      else proj$themes,
              theme_codes = if (is.null(proj$theme_codes)) empty_theme_codes() else proj$theme_codes,
              code_defs   = proj$code_defs,
              proposed_codes = proj$proposed_codes, ai_feedback = proj$ai_feedback, ai_runs = proj$ai_runs,
              questions = proj$questions)
  
  if (identical(new, project_snapshot())) {          # nothing will change, so nothing to flag
    dirty_srv(FALSE); session$sendCustomMessage("dirty", list(on = FALSE)); return(invisible())
  }
  just_loaded(TRUE)
  store$files <- new$files; store$codes <- new$codes
  store$themes <- new$themes; store$theme_codes <- new$theme_codes; store$code_defs <- new$code_defs
  store$proposed_codes <- new$proposed_codes; store$ai_feedback <- new$ai_feedback; store$ai_runs <- new$ai_runs
  store$questions <- new$questions
  showNotification("Project opened", duration = 2, type = "message")
}
# OPEN PROJECT: sidebar folder icon -> native file picker -> this
observeEvent(input$proj_file, {
  path <- input$proj_file$datapath[1]
  shinyjs::reset("proj_file")                        # so the same file can be picked again later
  if (isTRUE(dirty_srv())) {
    pending_project(path)
    showModal(modalDialog(
      title = "Open a different project?",
      p("Your current project has changes you have not saved to a file. Opening this one replaces it."),
      p(class = "text-muted small", "To keep them, click Cancel, then Save project, and open this file again."),
      footer = tagList(modalButton("Cancel"),
                       actionButton("confirm_open_project", "Open anyway", class = "btn-danger")),
      easyClose = TRUE))
    return()
  }
  load_project_file(path)
})
# LOAD PROJECT FILE
observeEvent(input$confirm_open_project, {
  removeModal()
  path <- pending_project(); req(path)
  pending_project(NULL)
  load_project_file(path)
})
  

  
# a few seconds after the last change, hand a snapshot to the browser to keep
snapshot_slow <- shiny::debounce(project_snapshot, 3000)
observeEvent(snapshot_slow(), {
  snap <- snapshot_slow()
  if (nrow(snap$files) == 0 && nrow(snap$codes) == 0) return()          # nothing worth keeping
  tmp <- tempfile(fileext = ".rds"); on.exit(unlink(tmp))

  saveRDS(c(list(version = 6), snap), tmp)
  
  session$sendCustomMessage("autosave_put", list(
    data    = jsonlite::base64_enc(readBin(tmp, "raw", file.info(tmp)$size)),
    stamp   = format(Sys.time(), "%Y-%m-%d %H:%M"),
    n_files = nrow(snap$files), n_codes = nrow(snap$codes)))
}, ignoreInit = TRUE)
 
observeEvent(input$autosave_fail, showNotification(
  "Autosave could not be stored in this browser (storage full or blocked). Use Save project.",
  type = "warning", duration = 8))
 
# on opening the app: offer to restore the last autosave
observeEvent(input$autosave_found, {
  a <- input$autosave_found
  showModal(modalDialog(
    title = "Restore your last session?",
    p("Found an autosave from ", strong(a$stamp), " (", a$n_files, " file(s), ", a$n_codes, " quoted segment(s))."),
    p(class = "text-muted small",
      "It is stored in this browser only. If you start fresh, it is kept until your next change replaces it."),
    footer = tagList(modalButton("Start fresh"),
                     actionButton("autosave_restore", "Restore", class = "btn-primary")),
    easyClose = FALSE))
})
observeEvent(input$autosave_restore, {
  removeModal()
  session$sendCustomMessage("autosave_get", list())
})
observeEvent(input$autosave_data, {
  tmp <- tempfile(fileext = ".rds"); on.exit(unlink(tmp))
  writeBin(jsonlite::base64_dec(input$autosave_data$b64), tmp)
  proj <- tryCatch(read_qcoder_project(tmp),
    error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
  req(proj)
  store$files       <- proj$files
  store$codes       <- proj$codes
  store$themes      <- if (is.null(proj$themes))      empty_themes()      else proj$themes
  store$theme_codes <- if (is.null(proj$theme_codes)) empty_theme_codes() else proj$theme_codes
  store$code_defs   <- proj$code_defs
  store$proposed_codes <- proj$proposed_codes
  store$ai_feedback    <- proj$ai_feedback
  store$ai_runs        <- proj$ai_runs
  store$questions      <- proj$questions
  showNotification("Session restored.", duration = 3)
})
  
quote_edit_server(input, output, session, store)   # change the code of a quote (R/quote_edit.R)
span_adjust_server(input, output, session, store)  # adjust where a quote starts and ends (R/span_adjust.R)
questions_server(input, output, session, store)    # interview questionnaires, on the Upload page (R/questions.R)
ai_page_server(input, output, session, store)      # 4. AI open coding page (R/ai_page.R)

} # end of server
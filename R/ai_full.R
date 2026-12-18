# ---------------------------------------------------------------------------------------
# STEP 5: "Code full text". The AI reads ALL the text of EVERY document for the chosen theme.
#
# What ends up in the code table (store$codes); the codes are placed inside the theme that was coded:
#   - AI quotes you accepted while training  -> coder = AI, status = "accepted"   (added when the run starts)
#   - new quotes found by this run           -> coder = AI, status = "unreviewed"
# Rows are only ever ADDED. Nothing in the code table is replaced or removed by a run; only you delete rows.
# A row is skipped if the same document + same span + same code is already in the code table.
#
# NOTHING IS LOST WHEN A RUN STOPS. The quotes of each request are put in the code table as soon as the
# model answers, so cancelling, closing the browser, or the model failing keeps everything found so far.
# Each fully coded document is written in the run log (store$ai_runs, one row per document), so the
# next run can skip the documents that are already done and carry on with the rest.
# A request that fails (no usable answer, or no answer within 15 minutes) is tried once more at the end.
#
# One request to the model per document (a document too long for the model's memory is cut into
# overlapping pieces; this is internal and never shown on screen). Between requests the app gets a
# moment to update the progress box and to notice the Cancel button.
# ---------------------------------------------------------------------------------------

qc_status_unreviewed <- "unreviewed"               # the one place this word is set
qc_mode_full         <- "open: full text"             # how a fully coded document is marked in the run log
qc_mode_full_closed  <- "closed: full text"           # the same for closed coding (a theme can be done once of each kind)

ai_full_server <- function(input, output, session, store, h) {

  job  <- reactiveValues(active = FALSE)              # is a run going on?
  st   <- new.env()                                   # the working state of the run
  last <- reactiveVal(NULL)                           # one-line report of the last run (this session only)
  code_cols <- c("segment_id", "qcoder_file_name", "char_start", "char_end", "quote", "code",
                 "comment", "created", "coder", "status")

  observe(shinyjs::toggleState("ai_full", condition = !nzchar(h$full_state()) && !job$active))

  output$ai_full_note <- renderUI({
    if (job$active) return(p(class = "small mt-3", "The full run is going. See the progress box in the corner."))
    id <- h$theme_id()
    closed <- h$is_closed()                           # closed coding needs no training: the codebook is enough
    n_examples <- if (is.null(id)) 0L else nrow(h$theme_material(id)$examples)
    tagList(
      if (!nzchar(h$full_state()) && closed) p(class = "small mt-3 mb-0",
        "The AI will use the codes already in this theme.")
      else if (!nzchar(h$full_state())) p(class = "small mt-3 mb-0", style = if (n_examples == 0) "color: var(--qcoder-warn);" else NULL,
        if (n_examples == 0) paste0("Caution: there are no coded or accepted quotes for this theme in the text you chose, so the AI has only the theme ",
                                    "definition to go on. Train the model or code some text in this theme first for better results.")
        else paste0("The AI will learn from ", n_examples, " quote(s) already coded or accepted for this theme in the text you chose.")),
      p(class = "text-muted small mt-3", em(
        if (nzchar(h$full_state())) h$full_state()
        else "Unlocked. The AI will read the text chosen under 'Text to code' (all the text if nothing is chosen).")),
      if (!is.null(last())) div(class = "alert alert-info py-2 small", last()))
  })

  # Which of the chosen stretches of text were already fully coded for a theme by an earlier full run
  # (from the run log). A stretch is one question's answer in one document, or a whole document.
  # An older log line without a question means the whole document was coded.
  seg_done <- function(id, segs, mode = qc_mode_full) {
    r <- store$ai_runs
    if (nrow(segs) == 0 || !"qcoder_file_name" %in% names(r)) return(logical(nrow(segs)))
    r <- r[r$theme_id == id & r$mode == mode & !is.na(r$qcoder_file_name), ]
    qk <- if ("qkey" %in% names(r)) r$qkey else rep(NA_character_, nrow(r))
    vapply(seq_len(nrow(segs)), function(i)
      any(r$qcoder_file_name == segs$qcoder_file_name[i] & (is.na(qk) | qk == segs$qkey[i])), logical(1))
  }

  # Work out the run: the instructions, and how the text is handed to the model.
  # A document goes to the model whole when it fits in the model's memory next to the instructions.
  # A longer document is cut into the largest pieces that fit, overlapping a little (see qc_split_docs).
  plan_run <- function(id, skip_done = TRUE) {
    fake   <- h$fake_model()
    model  <- if (fake) "test (fake model)" else input$ai_model
    ctx    <- qc_num_ctx(if (fake) NULL else model)
    theme  <- store$themes$theme[store$themes$theme_id == id][1]
    mat    <- h$theme_material(id)
    closed <- h$closed_spec(id)                       # NULL = open coding; otherwise the only codes the AI may use
    prompt <- qc_system_prompt(theme, h$stored_def(id), mat$examples, mat$bad, ctx, closed)
    segs   <- h$segments()                            # the text chosen under "Text to code" (all text if nothing is chosen)
    mode   <- if (is.null(closed)) qc_mode_full else qc_mode_full_closed
    done   <- seg_done(id, segs, mode)
    todo   <- if (skip_done) segs[!done, ] else segs
    list(model = model, ctx = ctx, theme = theme, mat = mat, prompt = prompt, closed = closed, mode = mode,
         n_done = sum(done), n_all = nrow(segs), segs = todo,
         groups = qs_requests(todo, qc_piece_chars(nchar(prompt$text), ctx)))   # one element = one request to the model
  }
  skip_done <- function() !isFALSE(input$ai_full_skip)                 # the tick box in the start box (ticked unless unticked)

  # ---- 1. click: say what will happen, and ask ----
  observeEvent(input$ai_full, {
    if (nzchar(h$full_state()) || job$active) return()
    id   <- h$theme_id()
    plan <- plan_run(id, TRUE)
    showModal(modalDialog(
      title = "Code the full text?",
      if (plan$n_done > 0) checkboxInput("ai_full_skip", width = "100%", value = TRUE, label = paste0(
        "Skip what is already fully coded for this theme: ", plan$n_done, " of the ", plan$n_all,
        " chosen part(s) of text (untick to code them again)")),
      uiOutput("ai_full_plan"),
      p(class = "text-muted small",
        "A local model can take a minute or two per request, so this may take a long time. ",
        "You can cancel while it runs. Whatever was found up to then is kept, and the next run can carry on from there."),
      p("The quotes are added to your code table as the run goes:"),
      tags$ul(
        tags$li("AI quotes you accepted while training: status ", strong("accepted")),
        tags$li("new quotes from this run: status ", strong(qc_status_unreviewed))),
      p(class = "text-muted small", "Their codes are placed inside the theme. They stay in the code table until you delete them yourself."),
      footer = tagList(modalButton("Not now"), actionButton("ai_full_start", "Start", class = "btn-primary")),
      easyClose = TRUE))
  })

  output$ai_full_plan <- renderUI({                   # follows the tick box
    id <- h$theme_id(); req(id)
    plan <- plan_run(id, skip_done())
    tagList(
      if (plan$n_all == 0) p(strong("No text matches the documents and questions chosen under 'Text to code'."))
      else if (length(plan$groups) == 0) p(strong("All the chosen text is already fully coded for this theme."),
                                           " Untick the box above to code it again.")
      else p("The AI will read the text chosen under 'Text to code': ",
             strong(format(sum(nchar(plan$segs$text)), big.mark = ",")), " characters in ",
             strong(length(unique(plan$segs$qcoder_file_name))), " document(s). That takes ",
             strong(length(plan$groups)), " request(s) to the model."),
      if (nzchar(plan$prompt$note)) p(class = "small", style = "color: var(--qcoder-warn);", plan$prompt$note),
      if (is.null(plan$closed) && nrow(plan$mat$examples) == 0) div(class = "alert alert-warning py-2 small",
        "Caution: there are no coded or accepted quotes for this theme in the text you chose, so the AI has only the theme definition to go on. ",
        "For better results, train the model or code some text in this theme first."))
  })

  # Add rows to the code table (only those not already there) and put their codes inside the theme.
  # Returns how many rows were really added.
  key <- function(d) paste(d$qcoder_file_name, d$char_start, d$char_end, tolower(trimws(d$code)), sep = " | ")
  add_rows <- function(rows, status, coder, theme_id, link = TRUE) {
    if (nrow(rows) == 0) return(0L)
    codes_all <- unique(rows$code)
    if (link) store$theme_codes <- dplyr::bind_rows(
      store$theme_codes, tibble::tibble(theme_id = rep(theme_id, length(codes_all)), code = codes_all)) |>
      dplyr::distinct()                               # the AI coded FOR this theme, so its codes sit inside the theme (closed coding: they already do)
    rows$status <- rep(status, nrow(rows))
    rows$coder  <- coder
    rows <- rows[!duplicated(key(rows)) & !key(rows) %in% key(store$codes), ]
    if (nrow(rows) == 0) return(0L)
    rows$segment_id <- max(c(0L, store$codes$segment_id)) + seq_len(nrow(rows))
    rows$comment    <- dplyr::coalesce(as.character(rows$comment), "")
    store$codes     <- dplyr::bind_rows(store$codes, rows[, code_cols])
    nrow(rows)
  }

  # ---- 2. start ----
  observeEvent(input$ai_full_start, {
    removeModal()
    if (nzchar(h$full_state()) || job$active) return()
    id   <- h$theme_id()
    plan <- plan_run(id, skip_done())
    if (length(plan$groups) == 0) { showNotification("Nothing to code: no chosen text is left to do for this theme.", duration = 5); return() }
    st$id      <- id
    st$theme   <- plan$theme
    st$def     <- h$stored_def(id)
    st$model   <- plan$model
    st$ctx     <- plan$ctx
    st$closed  <- plan$closed                         # closed coding: the codes the AI may use (NULL = open coding)
    st$mode    <- plan$mode
    st$prompt  <- plan$prompt                         # the instructions: written once, the same for every request
    st$mat     <- plan$mat                            # codes with quotes, rejected examples, what is already coded
    st$docs    <- store$files
    st$segs    <- plan$segs                           # the stretches of text to code (row number = its "seg" number)
    st$groups  <- plan$groups                         # the requests: each holds one or more stretches of ONE document
    st$queue   <- seq_along(plan$groups)              # the order of the requests; a failed one is put at the end once
    st$pos     <- 0L
    st$tries   <- integer(length(plan$groups))
    st$ok      <- logical(length(plan$groups))
    st$logged  <- integer()                           # stretches already written in the run log during this run
    st$warm    <- FALSE
    st$kept    <- tibble::tibble(qcoder_file_name = character(), char_start = integer(), char_end = integer(), code = character())
    st$n_added <- 0L; st$n_skipped <- 0L; st$reasons <- character(); st$streak <- 0L; st$last_error <- ""
    st$splits <- 0L; st$n0 <- length(plan$groups)       # requests cut in two after a timeout; the progress bar's length
    st$started <- Sys.time()

    # the AI quotes you accepted while training go into the code table straight away
    trained <- plan$mat$accepted
    st$n_trained <- add_rows(trained, "accepted", paste0(trained$coder, rep(paste0(" | ", st$theme), nrow(trained))), id, link = is.null(st$closed))

    st$progress <- shiny::Progress$new(session, min = 0, max = length(st$queue))
    st$progress$set(value = 0, message = "Coding the full text",
                    detail = paste0("Request 1 of ", length(st$queue), " is with the model..."))
    shinyjs::show("ai_full_cancel"); shinyjs::disable("ai_generate")
    st$awake <- qc_awake_start(input)                 # the computer is asked not to sleep until the run is over
    job$active <- TRUE
  })

  failed_docs <- function() unique(st$segs$qcoder_file_name[!seq_len(nrow(st$segs)) %in% st$logged])

  report <- function(how) {                           # the blue line under the button
    mins <- round(as.numeric(difftime(Sys.time(), st$started, units = "mins")), 1)
    reasons <- if (length(st$reasons) > 0)
      paste0(" Discarded: ", paste(names(table(st$reasons)), table(st$reasons), sep = ": ", collapse = "; "), ".") else ""
    not_done <- failed_docs()
    paste0(
      "Full run for '", st$theme, "' ", how, " after ", mins, " min. ",
      if (st$splits > 0) paste0(st$splits, " request(s) took too long for the model and were cut into smaller ones. ") else "",
      "Added to the code table: ", st$n_added, " new quote(s) as '", qc_status_unreviewed, "' and ",
      st$n_trained, " trained quote(s) as 'accepted'.",
      if (st$n_skipped > 0) paste0(" ", st$n_skipped, " were already in the code table and were skipped.") else "",
      reasons,
      if (length(not_done) > 0) paste0(" Not fully coded: ", paste(not_done, collapse = ", "),
                                       ". Click 'Code full text' again to carry on with these.") else "")
  }

  stop_run <- function() {                            # tidy up the screen, whether finished or stopped
    if (!is.null(st$progress)) { st$progress$close(); st$progress <- NULL }
    qc_awake_stop(st$awake); st$awake <- NULL
    shinyjs::hide("ai_full_cancel"); shinyjs::enable("ai_generate")
    job$active <- FALSE
  }

  observeEvent(input$ai_full_cancel, {
    if (!job$active) return()
    stop_run()
    last(report("cancelled"))
    showNotification("Run cancelled. What was found so far is kept in the code table.", duration = 6)
  })

  # ---- 3. one request to the model per turn ----
  observe({
    req(job$active)
    if (isTRUE(isolate(one_request()))) invalidateLater(200)               # come back for the next request
  })

  one_request <- function() {                         # returns TRUE while there is more to do
    if (!st$warm) { st$warm <- TRUE; return(TRUE) }                        # let the screen update before the first request
    st$pos <- st$pos + 1L
    k      <- st$queue[st$pos]                        # which request
    cols   <- c("qcoder_file_name", "char_start", "char_end", "code")
    existing <- dplyr::bind_rows(st$mat$coded, st$kept[, cols])            # so nothing is coded twice
    notes  <- character()
    res <- tryCatch(
      withCallingHandlers(
        qc_generate_batch(st$docs, st$theme, st$def, st$model,
                          existing = existing, round = 0L, num_ctx = st$ctx,
                          chunks = st$groups[[k]], prompt = st$prompt, closed = st$closed,
                          request = paste0("Code every individual idea in the text below that ", if (is.null(st$closed)) "relates to the theme" else "fits one of the allowed codes",
                                           ". A rich sentence can carry more than one idea: give each its own code. ",
                                           "There is no limit on the number of quotes: keep going until nothing more ",
                                           "in the text fits. If nothing fits, answer with an empty excerpts list.")),
        message = function(m) { notes <<- c(notes, trimws(conditionMessage(m))); invokeRestart("muffleMessage") }),
      error = function(e) { notes <<- c(notes, paste("The model's answer could not be used:", conditionMessage(e))); NULL })
    bad_answer <- grep("could not be used", notes, value = TRUE)
    st$tries[k] <- st$tries[k] + 1L

    timed_out <- length(bad_answer) > 0 && any(grepl("time(d)?[ -]?out", bad_answer, ignore.case = TRUE))
    halves    <- if (timed_out) qs_split_group(st$groups[[k]]) else NULL
    if (!is.null(halves)) {                           # too slow for one request: cut it in smaller ones (not a failure)
      new <- length(st$groups) + seq_along(halves)
      st$groups <- c(st$groups, halves)
      st$ok     <- c(st$ok, logical(length(halves))); st$tries <- c(st$tries, integer(length(halves)))
      st$ok[k]  <- TRUE                               # this request is replaced by the smaller ones
      st$queue  <- c(st$queue, new)
      st$splits <- st$splits + 1L
      st$streak <- 0L
    } else if (length(bad_answer) > 0 || is.null(res)) {     # no usable answer for this piece
      st$streak <- st$streak + 1L; st$last_error <- if (length(bad_answer) > 0) bad_answer[1] else "no answer"
      if (st$tries[k] == 1L) {                        # try it once more, at the end
        st$queue <- c(st$queue, k)
        if (!is.null(st$progress)) st$progress$set(value = st$pos)       # (the bar's length stays; the count below is right)
      }
    } else {
      st$streak <- 0L; st$ok[k] <- TRUE
      found <- res$proposed
      if (nrow(found) > 0) {                          # into the code table NOW, so a later stop cannot lose them
        st$kept <- dplyr::bind_rows(st$kept, found)
        n <- add_rows(found, qc_status_unreviewed, rep(paste0("AI: ", st$model, " | ", st$theme), nrow(found)), st$id, link = is.null(st$closed))
        st$n_added <- st$n_added + n; st$n_skipped <- st$n_skipped + (nrow(found) - n)
      }
      if (nrow(res$dropped) > 0) st$reasons <- c(st$reasons, res$dropped$reason)
      # A stretch of text (one question's answer in one document, or a whole document) is done when every
      # request that holds part of it has been answered: write it in the run log, so the next run can skip it.
      for (s in setdiff(unique(st$groups[[k]]$seg), st$logged)) {
        if (s %in% st$logged) next
        sg    <- st$segs[s, ]
        same  <- which(st$segs$qcoder_file_name == sg$qcoder_file_name & st$segs$qkey == sg$qkey)   # one question can be in several parts
        holds <- vapply(st$groups, function(g) any(same %in% g$seg), logical(1))
        if (!all(st$ok[holds])) next
        store$ai_runs <- dplyr::bind_rows(store$ai_runs, tibble::tibble(
          run_id = max(c(0L, store$ai_runs$run_id)) + 1L, created = as.character(Sys.time()), model = st$model,
          theme_id = st$id, theme_definition = st$def, mode = st$mode,
          qcoder_file_name = sg$qcoder_file_name, qkey = sg$qkey,
          n_proposed = NA_integer_, n_discarded = NA_integer_,          # not counted per stretch
          n_kept = sum(vapply(same, function(j) sum(st$kept$qcoder_file_name == sg$qcoder_file_name &
                                                    st$kept$char_start >= st$segs$start[j] & st$kept$char_end <= st$segs$end[j]), numeric(1)))))
        st$logged <- c(st$logged, same)
      }
    }

    if (st$streak >= 3) {                             # the model is not answering: stop (what was found is kept)
      stop_run()
      last(paste0(report("stopped because the model failed 3 times in a row"), " Last message: ", st$last_error))
      showNotification("The full run stopped because the model is not answering. What was found so far is kept.",
                       type = "error", duration = 10)
      qc_chime(session, input)
      return(FALSE)
    }
    if (st$pos >= length(st$queue)) {                 # finished
      stop_run()
      last(report("finished"))
      showNotification(paste0("Full run finished: ", st$n_added + st$n_trained, " quote(s) added to the code table."), duration = 8)
      qc_chime(session, input)
      return(FALSE)
    }

    n    <- length(st$queue)
    per  <- as.numeric(difftime(Sys.time(), st$started, units = "mins")) / st$pos
    left <- per * (n - st$pos)
    st$progress$set(value = min(st$pos, st$n0), detail = paste0(
      "Request ", st$pos + 1L, " of ", n, " is with the model",
      if (st$tries[st$queue[st$pos + 1L]] > 0) " (second try)" else "", ". ",
      if (left < 1) "Less than a minute" else paste("About", round(left), if (round(left) == 1) "minute" else "minutes"),
      " left. ", st$n_added, " quote(s) added so far."))
    TRUE
  }

  # ---- STEP 6: accept unreviewed quotes from the Codebook (tick quotes on the right, click the tick button) ----
  observeEvent(input$q_accept, {
    ids <- as.integer(input$quote_ids)
    hit <- store$codes$segment_id %in% ids & store$codes$status != "accepted"
    if (length(ids) == 0) { showNotification("Check at least one quote first.", type = "warning"); return() }
    if (!any(hit))        { showNotification("The checked quote(s) are already accepted.", duration = 3); return() }
    store$codes$status[hit] <- "accepted"
    showNotification(paste("Accepted", sum(hit), "quote(s)."), duration = 3)
  })
}

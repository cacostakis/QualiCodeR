# ---------------------------------------------------------------------------------------
# CHANGE THE CODE OF A QUOTE (Codebook, button bar under the quote list).
#
# Tick one or more quotes, click the tag button, pick an existing code or type a new one. Only the `code`
# cell of each quote changes. Its text, position, coder, status, comment and date stay as they are, so an
# AI quote keeps its origin ("AI: model | theme") even after you move it.
#
# Themes follow the code, not the quote: a quote sits under whichever themes its (new) code is in.
# A brand-new code has no theme yet, so its quote shows as unthemed until the code is placed.
#
# NOT ALLOWED: if the new code already covers the same or overlapping text in the same document (the same
# rule as when you code by hand), nothing is changed and you are told which quote(s) clash. With several
# quotes ticked it is all or nothing: untick the ones that clash and try again.
# ---------------------------------------------------------------------------------------

quote_edit_server <- function(input, output, session, store) {

  recode_ids <- reactiveVal(integer())                # the quotes that were ticked when the button was clicked

  observeEvent(input$q_recode, {
    ids <- as.integer(input$quote_ids)
    if (length(ids) == 0) {
      showNotification("Check at least one quote first.", type = "warning"); return()
    }
    recode_ids(ids)
    now <- unique(store$codes$code[store$codes$segment_id %in% ids])
    all <- sort(unique(c(store$codes$code, store$theme_codes$code)))
    all <- all[!is.na(all) & nzchar(all)]
    showModal(modalDialog(
      title = "Change code",
      p(class = "text-muted",
        paste0("Moves the ", length(ids), if (length(ids) == 1) " checked quote" else " checked quotes",
               " to another code. The text, coder and status stay as they are.")),
      if (length(now) > 0) p(class = "small", "Now under: ", strong(paste(now, collapse = ", "))),
      selectizeInput("recode_new", "New code", choices = all, selected = character(0), multiple = TRUE, width = "100%",
                     options = list(create = TRUE, maxItems = 1, plugins = list("remove_button"),
                                    placeholder = "Select a code or type a new one")),
      footer = tagList(modalButton("Cancel"),
                       actionButton("confirm_recode", "Change code", class = "btn-primary")),
      easyClose = TRUE
    ))
  })

  observeEvent(input$confirm_recode, {
    ids <- recode_ids()
    new <- stringr::str_squish(if (length(input$recode_new) == 0) "" else input$recode_new[1])
    if (!nzchar(new)) { showNotification("Choose or type a code first.", type = "warning"); return() }

    existing <- unique(c(store$codes$code, store$theme_codes$code))      # same name in other capitals = the same code
    same     <- existing[!is.na(existing) & tolower(existing) == tolower(new)]
    if (length(same) > 0) new <- same[1]

    rows <- store$codes[store$codes$segment_id %in% ids, ]
    move <- rows[tolower(rows$code) != tolower(new), ]                   # quotes already under that code stay as they are
    if (nrow(move) == 0) { showNotification("The checked quote(s) are already under that code.", duration = 3); return() }

    # clashes: the new code already covers part of the same text, or two of the moved quotes overlap each other
    there  <- store$codes[tolower(store$codes$code) == tolower(new), ]
    touch  <- function(a, b) a$qcoder_file_name == b$qcoder_file_name & a$char_start <= b$char_end & a$char_end >= b$char_start
    clash  <- vapply(seq_len(nrow(move)), function(i) {
      m <- move[i, ]
      any(touch(there, m)) ||
        any(touch(move[-i, ], m))
    }, logical(1))
    if (any(clash)) {
      bad <- move[clash, ]
      show <- paste0("“", substr(bad$quote, 1, 50), if (any(nchar(bad$quote) > 50)) "…" else "", "” (", bad$qcoder_file_name, ")")
      showNotification(HTML(paste0(
        "Not changed. '", htmltools::htmlEscape(new), "' already covers the same text as: <br>",
        paste(htmltools::htmlEscape(show), collapse = "<br>"),
        "<br>Uncheck ", if (nrow(bad) == 1) "that quote" else "those quotes", " and try again.")),
        type = "error", duration = 12)
      return()
    }

    store$codes$code[store$codes$segment_id %in% move$segment_id] <- new
    removeModal()
    showNotification(paste0("Moved ", nrow(move), " quote(s) to '", new, "'."), duration = 4)
  })
}

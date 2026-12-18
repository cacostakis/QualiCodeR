# ---------------------------------------------------------------------------------------
# AI TRAINING THAT KEEPS GOING UNTIL IT HAS THE NUMBER ASKED FOR (AI page, "Train the model").
#
# One training click used to be one request to the model, so asking for 10 quotes often gave 4. Now the app asks
# again, each time with passages the model has not read yet and for only the quotes still missing, and it stops
# at the FIRST of these (and tells the user which one):
#   1. it has the number of quotes asked for
#   2. the time limit is reached (default 10 minutes, checked between requests)
#   3. the pass limit is reached (default 6 requests)
#   4. the model finds no more: it sends nothing, or nothing usable twice in a row
#   5. there is no unread text left
#   6. the model does not answer
# Quotes kept in earlier passes of the same click are given to later passes as already coded, so none repeats.
# ---------------------------------------------------------------------------------------

qc_train_until <- function(pool, n, generate, max_minutes = 10, max_passes = 6L, progress = function(msg) invisible()) {
  # pool:     rows of qs_training_chunks() (the text the model may read)
  # generate: function(chunks, request, existing_extra) -> the result of qc_generate_batch()
  key      <- paste(pool$qcoder_file_name, pool$start)
  unread   <- seq_len(nrow(pool))
  kept     <- NULL; dropped <- NULL; asked <- 0L; last <- NULL
  t0       <- Sys.time(); pass <- 0L; empty_in_row <- 0L; failed <- FALSE
  reason   <- NULL

  repeat {
    left <- n - (if (is.null(kept)) 0L else nrow(kept))
    if (left <= 0L) { reason <- "it got all the quotes you asked for"; break }
    if (pass > 0L && as.numeric(difftime(Sys.time(), t0, units = "mins")) >= max_minutes) {
      reason <- paste0("the time limit was reached (", max_minutes, " minutes)"); break }
    if (pass >= max_passes) { reason <- paste0("the limit of ", max_passes, " requests to the model was reached"); break }
    if (length(unread) == 0L) { reason <- "all the chosen text has been read"; break }

    pass   <- pass + 1L
    n_ch   <- min(8L, max(3L, ceiling(left * 0.8)))
    take   <- unread[sample.int(length(unread), min(n_ch, length(unread)))]
    unread <- setdiff(unread, take)
    progress(paste0("Request ", pass, ": looking for ", left, if (left == 1) " more quote" else " more quotes"))

    saw_error <- FALSE
    res <- withCallingHandlers(
      generate(pool[take, ],
               paste0("Propose ", left, " quotes with codes, spread over the chunks. Give fewer only if the chunks really hold fewer passages that fit the theme."),
               if (is.null(kept)) NULL else kept[, c("qcoder_file_name", "char_start", "char_end", "code")]),
      message = function(m) if (grepl("could not be used", conditionMessage(m), fixed = TRUE)) saw_error <<- TRUE)
    last    <- res
    kept    <- dplyr::bind_rows(kept, res$proposed)
    dropped <- dplyr::bind_rows(dropped, res$dropped)
    asked   <- asked + as.integer(res$n_asked)

    if (saw_error && nrow(res$proposed) == 0L) { reason <- "the model did not give a usable answer"; failed <- TRUE; break }
    if (nrow(res$proposed) == 0L) {
      empty_in_row <- empty_in_row + if (res$n_asked == 0L) 2L else 1L      # an empty answer counts at once; all-discarded needs two
      if (empty_in_row >= 2L) { reason <- "the model could not find more that fit the theme"; break }
    } else empty_in_row <- 0L
  }

  if (is.null(last)) stop("No request to the model was made.")
  last$proposed <- if (is.null(kept)) last$proposed else kept
  last$dropped  <- if (is.null(dropped)) last$dropped else dropped
  last$n_asked  <- asked
  last$passes   <- pass
  last$stop     <- reason
  last$failed   <- failed
  last
}

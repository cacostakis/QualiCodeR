# ---------------------------------------------------------------------------------------
# WHEN A REQUEST TIMES OUT, HALVE IT (used by the full run in R/ai_full.R).
#
# A local model that writes slowly can take longer than the wait limit (15 minutes, options(qcoder.timeout)) to
# answer for a long document, and asking again with the same text would time out again. So a request that
# timed out is cut into two or three smaller requests instead, and those are put back in the queue.
#   - a request with several stretches of text is split between the stretches
#   - a request with one long stretch is cut into overlapping pieces (as for a long document, see qc_split_docs);
#     the part already read stays marked, so a quote on a cut is not coded twice
# Returns a list of smaller requests (same columns as the original), or NULL when it is already small
# (under `min_chars` x 2 characters) and cannot be split any further.
# ---------------------------------------------------------------------------------------

qs_split_group <- function(g, min_chars = 1500) {
  if (nrow(g) > 1) {
    h <- ceiling(nrow(g) / 2)
    return(list(g[seq_len(h), ], g[-seq_len(h), ]))
  }
  n <- nchar(g$text)
  if (is.na(n) || n < 2 * min_chars) return(NULL)
  p <- qc_split_docs(tibble::tibble(qcoder_file_name = g$qcoder_file_name, qcoder_text = g$text), ceiling(n / 2) + 700)
  if (nrow(p) < 2) return(NULL)
  off <- g$start - 1                                            # back to positions in the document
  p$start <- p$start + off; p$end <- p$end + off; p$fresh_from <- p$fresh_from + off
  if ("fresh_from" %in% names(g) && !is.na(g$fresh_from)) p$fresh_from[1] <- g$fresh_from     # what was read before stays read
  for (col in intersect(c("qkey", "context", "seg"), names(g))) p[[col]] <- g[[col]]
  lapply(seq_len(nrow(p)), function(i) p[i, ])
}

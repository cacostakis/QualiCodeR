# ---------------------------------------------------------------------------------------
# CO-OCCURRENCE OF CODES: which codes sit on the same text. A network (edge) table in long format.
#
# qc_cooccurrence(codes, themes_of) returns ONE ROW PER OVERLAP of two quotes with different codes, and every
# overlap appears TWICE: once with code A as code_1 and once with code A as code_2. So to see everything that
# co-occurs with a code, filter code_1 == "Challenge"; to count co-occurrences, count(code_1, code_2).
#
#   pair_id               the same number on both copies of an overlap (use it to drop the mirror copy: distinct(pair_id, .keep_all = TRUE))
#   document              the document both quotes sit in
#   code_1, code_2        the two codes (compared ignoring capital letters)
#   theme_1, theme_2      the theme(s) of each code; if a code is in several themes they share one cell, split by "; "
#   segment_id_1/_2       the quote's id in codes.csv
#   start_1/end_1/quote_1 where quote 1 sits in the document (1-based characters, end included) and its text
#   start_2/end_2/quote_2 the same for quote 2
#   overlap_start/_end    the stretch of text the two quotes share, with overlap_length (characters) and overlap_text
#   same_text             TRUE when both quotes cover exactly the same text
#
# Every quote counts, whoever coded it and whether or not it was reviewed (any quote in the codebook is active).
# Two quotes with the same code never overlap (the app does not allow it), so a code is never paired with itself.
# Saved as codes_cooccurrence.csv by R/export.R.
#
# `themes_of`: a table with code and themes (one row per code, themes joined by "; "); NULL leaves the theme columns empty.
# ---------------------------------------------------------------------------------------

qc_cooccurrence <- function(codes, themes_of = NULL) {
  empty <- tibble::tibble(pair_id = integer(), document = character(), code_1 = character(), code_2 = character(),
                          theme_1 = character(), theme_2 = character(), segment_id_1 = integer(), segment_id_2 = integer(),
                          start_1 = integer(), end_1 = integer(), quote_1 = character(),
                          start_2 = integer(), end_2 = integer(), quote_2 = character(),
                          overlap_start = integer(), overlap_end = integer(), overlap_length = integer(),
                          overlap_text = character(), same_text = logical())
  if (is.null(codes) || nrow(codes) == 0) return(empty)

  q <- codes |>
    dplyr::transmute(segment_id = as.integer(segment_id), doc = qcoder_file_name, s = as.integer(char_start),
                     e = as.integer(char_end), quote = as.character(quote), key = tolower(trimws(code)), code = trimws(code)) |>
    dplyr::filter(!is.na(key), nzchar(key), !is.na(s), !is.na(e))
  if (nrow(q) == 0) return(empty)

  th <- if (is.null(themes_of) || nrow(themes_of) == 0) tibble::tibble(key = character(), theme = character())
        else dplyr::transmute(themes_of, key = tolower(trimws(code)), theme = themes) |> dplyr::distinct(key, .keep_all = TRUE)
  q <- dplyr::left_join(q, th, by = "key")

  out <- dplyr::inner_join(q, q, by = "doc", suffix = c("_1", "_2"), relationship = "many-to-many") |>
    dplyr::filter(key_1 != key_2, s_1 <= e_2, s_2 <= e_1)            # different codes, any shared text; both orders are kept
  if (nrow(out) == 0) return(empty)

  out |>
    dplyr::mutate(
      pair_id        = dplyr::dense_rank(paste(pmin(segment_id_1, segment_id_2), pmax(segment_id_1, segment_id_2))),
      overlap_start  = pmax(s_1, s_2),
      overlap_end    = pmin(e_1, e_2),
      overlap_length = overlap_end - overlap_start + 1L,
      overlap_text   = stringr::str_sub(quote_1, overlap_start - s_1 + 1L, overlap_end - s_1 + 1L),
      same_text      = s_1 == s_2 & e_1 == e_2) |>
    dplyr::arrange(code_1, code_2, doc, s_1, s_2) |>
    dplyr::transmute(pair_id = as.integer(pair_id), document = doc, code_1, code_2, theme_1 = theme_1, theme_2 = theme_2,
                     segment_id_1, segment_id_2, start_1 = s_1, end_1 = e_1, quote_1, start_2 = s_2, end_2 = e_2, quote_2,
                     overlap_start, overlap_end, overlap_length, overlap_text, same_text)
}

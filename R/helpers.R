#_______________________________________________________________________-
# UNIVERSAL VARIABLES / FUNCTIONS 

# Uploading function
upload_modal <- function(type, cols) {
  body <- if (type == "csv_long") {
    radioButtons("text_col", "Which column holds the text to code?",
                 choices = cols, selected = character(0))
  } else {
    tagList(
      radioButtons("case_col", "Which column identifies the case (interview)?",
                   choices = cols, selected = character(0)),
      checkboxGroupInput("text_cols", "Which columns hold the text to code?",
                         choices = cols)
    )
  }
  modalDialog(
    title     = "Set up upload",
    body,
    footer    = tagList(modalButton("Cancel"),
                        actionButton("confirm_upload", "Confirm")),
    easyClose = FALSE
  )
}

# Function to maintain single row
doc_metadata <- function(df) {
  df |>
    dplyr::select(-dplyr::starts_with("qcoder_")) |>
    dplyr::select(dplyr::where(\(x) dplyr::n_distinct(x, na.rm = TRUE) <= 1)) |>
    dplyr::summarise(dplyr::across(dplyr::everything(), \(x) x[!is.na(x)][1]))
}

# Function to parse sentences
break_sentences <- function(x) {
  gsub("(?<=[.!?])\\s+(?=[A-Z\"(])", "\n", x, perl = TRUE)
}

# Function to create doc
make_doc <- function(text, meta, file_name, source_file) {
  doc <- tibble::tibble(
    qcoder_file_name   = file_name,
    qcoder_source_file = source_file,
    qcoder_upload_date = Sys.Date(),
    qcoder_text        = break_sentences(text)      
  )
  if (ncol(meta) > 0) doc <- dplyr::bind_cols(doc, meta)
  doc
}

# Empty versions of the two theme tables (used at start-up and when opening older projects)
empty_themes      <- function() tibble::tibble(theme_id = integer(), theme = character(),
                                               parent_id = integer(), created = character(),
                                               definition = character(), source = character())   # source: "" = made by a person, "AI: model" = made by the AI (Find sub-themes)

# Df for empty code definitions
empty_code_defs   <- function() tibble::tibble(code = character(), definition = character())

# AI open coding tables (empty until the AI page is used)
empty_proposed <- function() tibble::tibble(          # AI-proposed quotes: same columns as the code table, plus these
  segment_id = integer(), qcoder_file_name = character(), char_start = integer(), char_end = integer(),
  quote = character(), code = character(), comment = character(), created = character(), coder = character(),
  status = character(), theme_id = integer(), run_id = integer(), round = integer())
empty_ai_feedback <- function() tibble::tibble(       # rejected AI pairs, fed back into the next prompt
  feedback_id = integer(), run_id = integer(), theme_id = integer(), qcoder_file_name = character(),
  quote = character(), code = character(), reason = character(), note = character(),
  model = character(), created = character())
empty_ai_runs <- function() tibble::tibble(           # one row per AI run, for reproducibility
  run_id = integer(), created = character(), model = character(), theme_id = integer(),
  theme_definition = character(), mode = character(),
  n_proposed = integer(), n_kept = integer(), n_discarded = integer(),
  qcoder_file_name = character())                     # filled for a full run: the document that was fully coded

# Df for theme codes
empty_theme_codes <- function() tibble::tibble(theme_id = integer(), code = character())

#_____________ PREPARING FUNCTIONS
prepare_csv_long <- function(path, file_name, text_col) {
  raw <- readr::read_csv(path, show_col_types = FALSE)
  txt <- as.character(raw[[text_col]])
  txt <- txt[!is.na(txt) & trimws(txt) != ""]

  make_doc(paste(txt, collapse = "\n"),
           doc_metadata(dplyr::select(raw, -dplyr::all_of(text_col))),
           file_name, file_name)
}

prepare_docx <- function(path, file_name) {
  paras <- officer::read_docx(path) |>
    officer::docx_summary() |>
    dplyr::filter(content_type == "paragraph", !is.na(text), trimws(text) != "") |>
    dplyr::pull(text)
  make_doc(paste(paras, collapse = "\n"), tibble::tibble(), file_name, file_name)
}

prepare_csv_wide <- function(path, file_name, case_col, text_cols) {
  raw       <- readr::read_csv(path, show_col_types = FALSE)
  text_cols <- names(raw)[names(raw) %in% text_cols]      # reading order = file order
  base      <- tools::file_path_sans_ext(file_name)
  raw       <- dplyr::filter(raw, !is.na(.data[[case_col]]))
  cases     <- split(raw, factor(raw[[case_col]], levels = unique(raw[[case_col]])))

  docs <- purrr::imap(cases, \(piece, case_val) {
    lines <- purrr::map(seq_len(nrow(piece)), \(i) {
      ans  <- as.character(unlist(piece[i, text_cols], use.names = FALSE))
      keep <- !is.na(ans) & trimws(ans) != ""
      paste0(text_cols[keep], ": ", ans[keep])      # column name written into the text
    }) |> unlist()
    make_doc(paste(lines, collapse = "\n"),
             doc_metadata(dplyr::select(piece, -dplyr::all_of(text_cols))),
             paste0(base, "_", case_val), file_name)
  })
  dplyr::bind_rows(unname(docs)) |> dplyr::filter(qcoder_text != "")
}

#_____________ BUILDING FUNCTIONS
build_csv_long <- function(files, chosen) {
  purrr::map2(files$datapath, files$name, \(p, n) prepare_csv_long(p, n, chosen)) |>
    dplyr::bind_rows()
}
build_docx <- function(files) {
  purrr::map2(files$datapath, files$name, prepare_docx) |> dplyr::bind_rows()
}
build_csv_wide <- function(files, case_col, text_cols) {
  prepare_csv_wide(files$datapath[1], files$name[1], case_col, text_cols)
}

#_____________ RDS Project Upload 
# Opens a project file of ANY age: whatever an older file is missing is filled in below, so old
# projects keep opening as the app grows. (dev/check_old_projects.R tests this.)
# A file that cannot be read at all gets a plain message saying why, not R's own wording.
read_qcoder_project <- function(path) {
  if (isTRUE(file.info(path)$size == 0))
    stop("This project file is empty (0 KB), so there is nothing in it to open. It was probably damaged while ",
         "it was being saved. Open an earlier save, or restart the app and use 'Restore' if it offers your last session.",
         call. = FALSE)
  proj <- tryCatch(readRDS(path), error = function(e)
    stop("This file could not be read. It is damaged, or it is not a QualiCodeR project file. (R said: ",
         conditionMessage(e), ")", call. = FALSE))
  if (!is.list(proj) || !all(c("files", "codes") %in% names(proj))) {
    stop("That doesn't look like a QualiCodeR project file.", call. = FALSE)
  }
  if (!"coder" %in% names(proj$codes))                      # older project files: no coder recorded
    proj$codes$coder <- rep("", nrow(proj$codes))

  if (is.null(proj$themes))      proj$themes      <- empty_themes()      # the earliest files: no themes at all
  if (is.null(proj$theme_codes)) proj$theme_codes <- empty_theme_codes()
  if (!is.null(proj$themes) && !"definition" %in% names(proj$themes))   # older files: no theme definitions
    proj$themes$definition <- rep("", nrow(proj$themes))
  if (!is.null(proj$themes) && !"source" %in% names(proj$themes))       # older files: every theme was made by a person
    proj$themes$source <- rep("", nrow(proj$themes))
  
  if (is.null(proj$code_defs)) proj$code_defs <- empty_code_defs()      # older files: no code definitions
  if (!"status" %in% names(proj$codes))                     # older files: every quote was made by a person = accepted
    proj$codes$status <- rep("accepted", nrow(proj$codes))
  if (is.null(proj$proposed_codes)) proj$proposed_codes <- empty_proposed()     # older files: no AI tables
  if (is.null(proj$ai_feedback))    proj$ai_feedback    <- empty_ai_feedback()
  if (is.null(proj$ai_runs))        proj$ai_runs        <- empty_ai_runs()
  proj$codes$status[proj$codes$status %in% "AI unreviewed"] <- "unreviewed"   # the status word was renamed
  proj$questions <- qs_fill(proj$questions)                 # older files: no questionnaires, or not all of their tables
  if (!"qcoder_file_name" %in% names(proj$ai_runs))         # older files: runs were not logged per document
    proj$ai_runs$qcoder_file_name <- rep(NA_character_, nrow(proj$ai_runs))
  proj
}


# Split a document into: up to n_words before | the quote | up to n_words after
context_parts <- function(text, start, end, n_words = 100) {
  before <- substr(text, 1, start - 1)
  quote  <- substr(text, start, end)
  after  <- substr(text, end + 1, nchar(text))

  b <- gregexpr("\\S+", before)[[1]]                 # word positions
  cut_before <- b[1] != -1 && length(b) > n_words
  if (cut_before) before <- substr(before, b[length(b) - n_words + 1], nchar(before))

  a <- gregexpr("\\S+", after)[[1]]
  cut_after <- a[1] != -1 && length(a) > n_words
  if (cut_after) after <- substr(after, 1, a[n_words] + attr(a, "match.length")[n_words] - 1)

  list(before = before, quote = quote, after = after,
       cut_before = cut_before, cut_after = cut_after)
}


# Where quotes of one code cover overlapping text (used after a merge, so a code never has overlapping quotes),
# ONE is kept exactly as it was (its own span, coder and status):
#   - an accepted quote (a person's, or an AI quote you accepted) beats an unreviewed AI quote
#   - otherwise the quote that starts earlier is kept
# Comments on a dropped quote are added to the kept one, so nothing you wrote is lost.
merge_overlaps <- function(codes, files, code_name) {
  hit  <- codes$code == code_name
  mine <- codes[hit, ]
  mine <- mine[order(mine$qcoder_file_name, mine$status != "accepted", mine$char_start, mine$segment_id), ]   # best first
  keep <- rep(FALSE, nrow(mine))
  for (i in seq_len(nrow(mine))) {
    k <- which(keep & mine$qcoder_file_name == mine$qcoder_file_name[i] &
                 mine$char_start <= mine$char_end[i] & mine$char_end >= mine$char_start[i])
    if (length(k) == 0) { keep[i] <- TRUE; next }
    c_i <- mine$comment[i]
    if (!is.na(c_i) && nzchar(c_i) && !isTRUE(grepl(c_i, mine$comment[k[1]], fixed = TRUE)))
      mine$comment[k[1]] <- if (is.na(mine$comment[k[1]]) || mine$comment[k[1]] == "") c_i
                            else paste(mine$comment[k[1]], c_i, sep = "\n")
  }
  dplyr::bind_rows(codes[!hit, ], mine[keep, ]) |>
    dplyr::arrange(segment_id)
}


# Narrow nav bar strip
nav_btn <- function(id, icon_name, tip) {
  actionButton(id, NULL, icon = icon(icon_name), title = tip, class = "qc-nav btn-outline-secondary")
}



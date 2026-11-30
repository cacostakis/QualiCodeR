# Check that project files saved by OLDER versions of the app still open in the current version.
# Run this file whenever the project format changes (a new table, a new column, a new version number).
# It builds small made-up projects in each old format, opens them with the app's reader, and stops with
# an error if anything is missing afterwards. It also checks the messages for an empty or damaged file.
pkgload::load_all(".")

txt   <- "First made up sentence.\nSecond made up sentence.\nThird made up sentence."
files <- tibble::tibble(qcoder_file_name = "old_doc.docx", qcoder_source_file = "old_doc.docx",
                        qcoder_upload_date = as.Date("2026-10-01"), qcoder_text = txt)
codes <- tibble::tibble(segment_id = 1:2, qcoder_file_name = "old_doc.docx", char_start = c(1L, 25L), char_end = c(23L, 48L),
                        quote = c("First made up sentence.", "Second made up sentence."), code = c("Old code A", "Old code B"),
                        comment = c("", "a note"), created = "2026-10-01 10:00:00")
themes      <- tibble::tibble(theme_id = 1L, theme = "Old theme", parent_id = NA_integer_, created = "2026-10-01")
theme_codes <- tibble::tibble(theme_id = 1L, code = "Old code A")

old_formats <- list(
  "earliest: documents and quotes only"  = list(files = files, codes = codes),
  "version 3: plus themes"               = list(version = 3, files = files, codes = codes, themes = themes, theme_codes = theme_codes),
  "version 5: plus coder, status, AI"    = list(version = 5, files = files,
      codes = dplyr::mutate(codes, coder = "Tester", status = c("accepted", "AI unreviewed")),
      themes = dplyr::mutate(themes, definition = ""), theme_codes = theme_codes, code_defs = empty_code_defs(),
      proposed_codes = empty_proposed(), ai_feedback = empty_ai_feedback(),
      ai_runs = dplyr::select(empty_ai_runs(), -qcoder_file_name))
)

must_have <- c("files", "codes", "code_defs", "proposed_codes", "ai_feedback", "ai_runs", "questions")
for (nm in names(old_formats)) {
  f <- tempfile(fileext = ".rds"); saveRDS(old_formats[[nm]], f)
  p <- read_qcoder_project(f)
  stopifnot(
    all(must_have %in% names(p)),
    all(c("coder", "status") %in% names(p$codes)),
    !any(p$codes$status == "AI unreviewed"),                    # the old status word is converted
    "qcoder_file_name" %in% names(p$ai_runs),
    all(c("scripts", "script_questions", "doc_scripts", "marks", "candidates", "searched") %in% names(p$questions)),
    nrow(p$codes) == 2, identical(p$files$qcoder_text, txt))
  dir <- qc_write_project_folder(c(list(version = 6), p[setdiff(names(p), "version")]))   # and it saves in today's format
  stopifnot(file.exists(file.path(dir, "project.rds")), file.exists(file.path(dir, "quotes_for_analysis.csv")))
  message("OK   ", nm)
}

empty <- tempfile(fileext = ".rds"); file.create(empty)
junk  <- tempfile(fileext = ".rds"); writeLines("this is not a project", junk)
msg <- function(f) tryCatch({ read_qcoder_project(f); "no error" }, error = conditionMessage)
stopifnot(grepl("empty", msg(empty)), grepl("could not be read", msg(junk)))
message("OK   an empty file and a damaged file both give a clear message")
message("All old project formats open.")

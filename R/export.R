# ---------------------------------------------------------------------------------------
# SAVE PROJECT = a project FOLDER.
#
#   project.rds   the project itself. This is the ONLY file the app reads when you open a project.
#   *.csv         readable COPIES of every table, to open in Excel, Stata, R, ... and look around.
#                 They are written fresh on every Save. Changing a .csv does NOT change the project
#                 (on purpose: quotes are stored as positions in the document text, and a spreadsheet
#                 program can alter long text when it saves a file).
#   READ_ME.txt   says the above.
#
# qc_write_project_folder() writes all of it into a temporary folder and returns that folder's path.
# The browser then copies the files into the folder you chose (Chrome/Edge), or downloads them as one .zip.
# ---------------------------------------------------------------------------------------

qc_write_project_folder <- function(proj) {
  dir <- file.path(tempfile("qc_save_"), "qcoder_project")
  dir.create(dir, recursive = TRUE)
  saveRDS(proj, file.path(dir, "project.rds"))

  # UTF-8 with the mark Excel needs to show accents correctly; empty cells instead of "NA"
  csv <- function(x, name) readr::write_excel_csv(x, file.path(dir, name), na = "")

  th <- proj$themes
  th$theme_path <- vapply(th$theme_id, function(i) th_path(th, i), character(1))      # e.g. "Barriers > Trust"
  q  <- proj$questions
  script_name <- function(id) q$scripts$script[match(id, q$scripts$script_id)]

  csv(proj$codes,     "codes.csv")                    # one row per coded quote
  csv(proj$files,     "documents.csv")                # one row per document, with its full text
  csv(th,             "themes.csv")
  csv(dplyr::left_join(proj$theme_codes, th[, c("theme_id", "theme", "theme_path")], by = "theme_id"), "theme_codes.csv")
  csv(proj$code_defs, "code_definitions.csv")
  csv(dplyr::mutate(q$script_questions, questionnaire = script_name(script_id), .before = 1), "questionnaires.csv")
  csv(dplyr::mutate(q$doc_scripts, questionnaire = script_name(script_id)), "questionnaire_documents.csv")
  csv(dplyr::mutate(q$marks, questionnaire = script_name(script_id),
                    question = ifelse(q_no == 0, "Not under any question",
                                      q$script_questions$question[match(paste(script_id, q_no),
                                                                        paste(q$script_questions$script_id, q$script_questions$q_no))])),
      "question_marks.csv")                           # where each question sits in each document
  csv(proj$proposed_codes, "ai_training_cards.csv")
  csv(proj$ai_feedback,    "ai_rejected_examples.csv")
  csv(proj$ai_runs,        "ai_run_log.csv")

  # One ready-to-analyse table: one row per coded quote, with everything about it joined on.
  # A code that sits in several themes keeps ONE row; its themes are listed in one cell, separated by "; ".
  themes_of <- dplyr::left_join(proj$theme_codes, th[, c("theme_id", "theme_path")], by = "theme_id") |>
    dplyr::group_by(code) |>
    dplyr::summarise(themes = paste(sort(unique(theme_path)), collapse = "; "), .groups = "drop")
  doc_info <- proj$files[, setdiff(names(proj$files), "qcoder_text"), drop = FALSE]    # the document's details, without its text
  flat <- proj$codes |>
    dplyr::left_join(themes_of, by = "code") |>
    dplyr::left_join(dplyr::rename(proj$code_defs, code_definition = definition), by = "code") |>
    dplyr::left_join(doc_info, by = "qcoder_file_name")
  csv(flat, "quotes_for_analysis.csv")
  try(csv(qc_cooccurrence(proj$codes, themes_of), "codes_cooccurrence.csv"), silent = TRUE)    # an extra table: a problem here never stops Save

  writeLines(c(
    "QualiCodeR project folder",
    paste("Saved:", format(Sys.time(), "%Y-%m-%d %H:%M")),
    "",
    "project.rds   The project itself. To continue working, open THIS file in QualiCodeR (folder icon).",
    "*.csv         Readable copies of the project's tables, written again on every Save.",
    "              Open them freely to look around or analyse. Changing them does NOT change the project.",
    "",
    "Start with quotes_for_analysis.csv: one row per coded quote, with its code, theme(s), coder, status,",
    "interview question and the details of its document.",
    "codes_cooccurrence.csv: one row per overlap of two quotes with different codes, listed twice (code A as code_1 and as",
    "code_2), with both quotes' positions and text, the overlapping text, and the themes. Filter code_1 to see all co-occurrences.",
    "",
    "Note: documents.csv holds each document's full text in one cell. Excel shows at most 32,767 characters",
    "of a cell, so very long documents look cut off there. The file itself is complete."),
    file.path(dir, "READ_ME.txt"))
  dir
}

# The same folder as one .zip (for browsers that cannot write into a folder). Returns the .zip's path.
qc_zip_project_folder <- function(dir) {
  zipfile <- paste0(dir, ".zip")
  zip::zipr(zipfile, dir)
  zipfile
}

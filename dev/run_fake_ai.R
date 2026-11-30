# Run the app with a FAKE model, to test the AI page without Ollama.
# The fake model copies the first lines of each text chunk and calls them "Fake code 1", "Fake code 2", ...
# It also sends one invented quote, so you can see a discard. Nothing is sent anywhere.
# To use the real model again, run dev/run.R in a fresh R session.
pkgload::load_all(".")

options(qcoder.ask = function(system, user) {
  Sys.sleep(1.5)                                                     # pretend to think, so progress and Cancel can be seen
  if (file.exists("dev/.fail_next")) {                               # to test a failed request: create this empty file
    unlink("dev/.fail_next"); stop("pretend failure (test)")
  }
  parts <- strsplit(user, "[[]CHUNK [0-9]+[]]\n")[[1]][-1]          # the text of each chunk
  out <- list(list(chunk = 1L, code = "Fake invented quote", quote = "This sentence is not in any document."))
  for (k in seq_along(parts)) {
    lines <- strsplit(trimws(parts[k]), "\n")[[1]]
    for (ln in utils::head(lines[nzchar(trimws(lines))], 2))
      out[[length(out) + 1]] <- list(chunk = k, code = paste("Fake code", length(out)), quote = ln)
  }
  list(excerpts = out)
})

# The same for "Find interview questions": a fake model that pairs each question with a line that looks like
# an interviewer's turn (a short label and a colon at the start of the line). For the first question it also
# offers a second place, and it finds nothing for the last question, so you can see both cases.
options(qcoder.ask_questions = function(system, user) {
  Sys.sleep(1.5)
  q_nos  <- as.integer(sub("^Q([0-9]+)\\..*$", "\\1", grep("^Q[0-9]+\\. ", strsplit(system, "\n")[[1]], value = TRUE)))
  lines  <- strsplit(user, "\n")[[1]]
  asked  <- lines[grepl("^[A-Za-z ]{1,25}:", lines) & grepl("\\?", lines)]
  out <- list()
  for (k in seq_along(q_nos)) {
    if (k > length(asked) || (k == length(q_nos) && length(q_nos) > 1)) next
    out[[length(out) + 1]] <- list(question = q_nos[k], rank = 1L, quote = sub("^[A-Za-z ]{1,25}:\\s*", "", asked[k]))   # without the label on purpose
    if (k == 1 && length(asked) > 1) out[[length(out) + 1]] <- list(question = q_nos[k], rank = 2L, quote = asked[2])
  }
  list(matches = out)
})

run_app(launch.browser = interactive(), port = 3939)

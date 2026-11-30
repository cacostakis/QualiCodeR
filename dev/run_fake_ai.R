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

run_app(launch.browser = interactive(), port = 3939)

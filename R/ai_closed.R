# ---------------------------------------------------------------------------------------
# AI CLOSED CODING: "Coding with your existing codebook" (AI page).
#
# The same as open coding (same training batches, review cards, full run, text to code, saving), with ONE difference:
# the AI may only use the codes that are already in the chosen theme (and its sub-themes). It is told each code with its
# definition and example quotes, and it may not make up a code. Three guards keep it closed:
#   1. the instructions say so;
#   2. the model's answer must follow a format in which "code" can only be one of those names (Ollama enforces this);
#   3. R checks every code again and discards a quote whose code is not one of them (matched ignoring capitals).
# A code with no quotes yet is still offered (with its definition, if it has one).
# This file holds the working parts; R/ai_core.R calls them when it is given `closed`.
#
# `closed` is a table with the columns code and definition: the codes the AI may use.
# ---------------------------------------------------------------------------------------

# the codes of a theme (and its sub-themes) with their definitions: what the AI may use
qc_closed_spec <- function(theme_codes, themes, theme_id, code_defs) {
  ids   <- c(theme_id, th_descendants(themes, theme_id))
  codes <- sort(unique(trimws(theme_codes$code[theme_codes$theme_id %in% ids])))
  codes <- codes[!is.na(codes) & nzchar(codes)]
  tibble::tibble(code = codes,
                 definition = dplyr::coalesce(code_defs$definition[match(codes, code_defs$code)], ""))
}

# the code spelled as in the codebook, or NA when it is not one of the allowed codes
qc_closed_match <- function(code, allowed) {
  key <- function(x) tolower(stringr::str_squish(as.character(x)))
  allowed[match(key(code), key(allowed))]
}

qc_answer_schema_closed <- function(codes) {
  s <- qc_answer_schema()
  s$properties$excerpts$items$properties$code <- list(
    type = "string", enum = as.list(codes), description = "One of the allowed code names, copied exactly")
  s
}

# Every allowed code once, with its meaning and example quotes. No code is left out and no quote is shortened;
# if the quotes do not all fit in `budget_chars`, every code first gets one quote, then a second, and so on.
qc_closed_block <- function(closed, examples = NULL, budget_chars = 6000) {
  ex <- if (is.null(examples) || nrow(examples) == 0) tibble::tibble(key = character(), quote = character())
        else tibble::tibble(key = tolower(stringr::str_squish(as.character(examples$code))),
                            quote = stringr::str_squish(as.character(examples$quote))) |>
          dplyr::filter(!is.na(key), !is.na(quote), nzchar(quote)) |> dplyr::distinct()
  keys   <- tolower(stringr::str_squish(closed$code))
  picked <- stats::setNames(vector("list", nrow(closed)), keys)
  used   <- 0; n_all <- 0L
  for (r in seq_len(max(c(1L, table(ex$key))))) for (k in keys) {
    q <- ex$quote[ex$key == k]
    if (length(q) < r) next
    line <- paste0("    - \"", q[r], "\"")
    n_all <- n_all + 1L
    if (r > 1 && used + nchar(line) > budget_chars) { n_all <- n_all - 1L; next }
    picked[[k]] <- c(picked[[k]], line); used <- used + nchar(line)
  }
  blocks <- vapply(seq_len(nrow(closed)), function(i) paste0(
    "CODE: ", closed$code[i],
    if (nzchar(closed$definition[i])) paste0("\n  Meaning: ", stringr::str_squish(closed$definition[i])) else "",
    if (length(picked[[keys[i]]]) > 0) paste0("\n  Example quotes:\n", paste(picked[[keys[i]]], collapse = "\n")) else "\n  (no example quotes yet)"),
    character(1))
  total <- nrow(ex[ex$key %in% keys, ])
  list(text = paste0("\nTHE ALLOWED CODES. These are the ONLY codes you may use.\n\n", paste(blocks, collapse = "\n\n"), "\n"),
       note = if (n_all < total) paste0("To fit the model's memory, the AI was shown all ", nrow(closed), " codes but only ",
                                        n_all, " of ", total, " example quotes.") else "")
}

qc_closed_prompt <- function(theme, definition, codes_text = "", rejected_text = "") {
  paste0(
"You are helping a researcher apply an EXISTING set of qualitative codes to interview or survey text. This is closed coding: you may NOT make up codes.

THEME: ", theme, "
THEME DEFINITION: ", definition, "

Task: from the numbered text chunks you are sent, find the individual ideas that fit one of the allowed codes below, and give each the code and the quote that supports it.

Rules:
- Use ONLY the allowed codes, written exactly as listed. Never invent, rename or combine codes. If an idea fits none of them, leave it out.
- Look for individual ideas. A single sentence can hold more than one idea: when it carries several ideas that fit different allowed codes, give each its own code (the same quote, or overlapping quotes, once for each code). Do not skip an idea because the sentence already has a code.
- One code describes ONE idea. For each idea, first copy the quote, then choose the allowed code.
- Copy each quote EXACTLY, character for character, from its chunk. Never paraphrase or fix typos.
- A quote must be long enough to understand the ONE idea it is coded for. That is usually 1 to 2 sentences, and sometimes more. A quote is never longer than 600 characters (about 100 words): if the idea runs longer than that, choose the part that carries it best. If one sentence is vague on its own (for example \"I don't know\"), include the explanation around it.
- Only use passages that fit an allowed code. If nothing in the chunks fits, still answer in the required JSON format, with an empty excerpts list.
", codes_text, rejected_text)
}

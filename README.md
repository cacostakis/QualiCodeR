# QualiCodeR

A point-and-click tool for qualitative coding, built with R and Shiny. Upload interview or survey text, code it by hand, organise your codes into themes, and optionally let an AI model that runs on your own computer help with the coding.

*Status: early development. Features and file formats may change.*

## Install and run

```r
install.packages("pak")
pak::pak("cacostakis/QualiCodeR")
QualiCodeR::run_app()
```

- Use Chrome or Edge. The Save window needs one of them; other browsers fall back to a normal download.
- The AI features need [Ollama](https://ollama.com) installed and running, with at least one local model (for example `ollama pull gemma2`). Everything else works without it.

## What you can do

### 1. Upload

<!-- screenshot: Upload page -->

- **Documents.** Word files (`.docx`), or `.csv` files in long format (one row per piece of text) or wide format (one row per interview, split into one document per case).
- **Interview questionnaires.** Name a questionnaire, then type or paste its questions (numbered automatically) or load them from a `.csv`. Say which documents use it.
- **Open a saved project** (`.rds`) with the folder icon.

### 2. Code by hand

<!-- screenshot: Code text page -->

- **Code text.** Select text, type a new code or pick an existing one, and add it. The same text can carry several codes; overlapping codes show darker.
- **Themes and comments while coding.** Put a code into one or more themes, and add a comment to a quote.
- **Coder.** Each quote records who coded it.
- **Identify interview questions.** Select a question in the document and mark which question of the questionnaire it is. The text up to the next question then belongs to that question. Text can also be marked "Not under any question".

### 3. Codebook: organise and make sense of codes

<!-- screenshot: Codebook page -->

- **Codes.** See every code with its frequency, number of cases, coder and status. Rename, merge, define, and move codes under themes.
- **Themes.** Add, rename, merge, delete and define themes, and nest them in a hierarchy up to three levels deep.
- **Quotes.** Click a code or theme to see its quotes. See a quote in its surrounding text, add comments, change the coder, accept AI quotes, or delete.
- **Filters.** Narrow the codebook by coder, status (accepted or unreviewed), document, interview question, quotes with a comment, or a search word in code names and quotes.

### 4. AI coding (optional)

<!-- screenshot: AI open coding page -->

The AI codes one theme at a time, using the theme's name and definition. It runs through Ollama on your own computer.

- **Choose the text.** Code all text, or only chosen documents, chosen interview questions, or both.
- **Train the AI.** It proposes a few coded quotes at a time. You reword, accept or reject each one, with a reason. Your decisions, and the quotes already coded in the theme, are shown to it as examples in later requests. (The model itself is not changed.)
- **Code the full text.** When the proposals look right, run the AI across all the chosen text. Quotes are saved as it goes, so a run can be stopped and picked up later.
- **Review in the codebook.** AI quotes arrive with the AI as coder and the status "unreviewed", highlighted in a different colour. Accept them, and carry on grouping and organising as with your own codes.

### 5. Save your project and use the data

- **Save and reopen.** Save your project as one `.rds` file and continue later. The app also keeps an autosave in your browser and warns about unsaved changes.
- **Use the data in R.** The project file is a list of data frames:

  ```r
  p <- readRDS("my_project.rds")
  ```

  | Table | What it holds |
  |---|---|
  | `p$files` | one row per document, with its text and any extra columns from your upload |
  | `p$codes` | one row per coded quote: document, position, quote, code, comment, coder, status, interview question |
  | `p$themes` | themes, their parent theme and definition |
  | `p$theme_codes` | which codes sit in which themes |
  | `p$code_defs` | code definitions |
  | `p$questions` | questionnaires, their questions, and where each question sits in each document |
  | `p$proposed_codes`, `p$ai_feedback`, `p$ai_runs` | AI training cards, rejected examples, and a log of AI runs |

- **Ideas for analysis outside the app:**
  - count or compare codes by interview question, document, or any extra column from your upload (for example region or school type);
  - code co-occurrence: find text where two codes overlap;
  - compare what different coders, or the AI and a person, coded in the same text.

## Planned, not built yet

- **AI question identification:** the AI suggests where each questionnaire question sits in a document, for you to confirm.
- **AI theme detection:** the AI suggests themes (groups of codes) instead of individual codes.
- **Closed AI coding:** the AI applies only codes that already exist in the project.
- **Export to separate files** (for example `.csv`), in addition to the project file.

## Your data

Run locally, QualiCodeR keeps your text on your own computer. The AI features use only models that run on your computer through Ollama; models that run on someone else's servers are hidden. Saved project files contain your full text and codes, so treat them like the original data and never commit them. `.gitignore` excludes `*.rds`.

## Contributing

Issues and suggestions are welcome. This is a young project, so please open an issue before sending a large change.

## Licence

To be added.

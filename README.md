# QualiCodeR

A point-and-click tool for qualitative coding, built with R and Shiny. Upload interview or survey text, code it by hand, organise your codes into themes, and optionally let an AI model that runs on your own computer help with the coding.

*Status: early development. Features and file formats may change.*

## Install and run

```r
install.packages("pak")
pak::pak("cacostakis/QualiCodeR")
QualiCodeR::run_app()
```

- Use Chrome or Edge. Saving straight into a folder needs one of them; other browsers download the project as one `.zip`.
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
- **Find interview questions.** Instead of marking questions by hand, let the AI suggest where each question of a questionnaire is first asked in each document (up to three places per question). You accept or reject each suggestion; accepting one marks the question.

### 5. Save your project and use the data

**Save** (the download icon) writes a project folder. Pick or create an empty folder the first time; later saves update the same folder. The app also keeps an autosave in your browser and warns about unsaved changes.

```
my_project/
├── project.rds                  the project itself
├── READ_ME.txt                  a short note on what is in the folder
│
├── quotes_for_analysis.csv      START HERE: one row per coded quote, with everything joined on
│
├── codes.csv                    one row per coded quote
├── documents.csv                one row per document, with its full text
├── themes.csv                   themes, their parent theme and definition
├── theme_codes.csv              which codes sit in which themes
├── code_definitions.csv         code definitions
│
├── questionnaires.csv           each questionnaire's questions
├── questionnaire_documents.csv  which documents use which questionnaire
├── question_marks.csv           where each question sits in each document
│
├── ai_training_cards.csv        AI quotes proposed during training, and what you decided
├── ai_rejected_examples.csv     AI quotes you rejected, with your reason
└── ai_run_log.csv               a log of AI runs
```

**Which file do I use?**

| I want to... | Use |
|---|---|
| carry on working in QualiCodeR | `project.rds`, opened with the folder icon. This is the only file the app reads. |
| look at or analyse the coding in Excel, Stata or anything else | `quotes_for_analysis.csv`. It has the quote, code, themes, coder, status, interview question, and the details of its document. |
| work with one table on its own | the matching `.csv` |
| analyse in R | `project.rds`: `p <- readRDS("my_project/project.rds")` gives a list of the same tables (`p$codes`, `p$files`, `p$themes`, ...) |

**Three things to know**

- **The `.csv` files are copies for reading.** They are written again on every save. Changing one does not change your project.
- **To share or back up a project, keep the whole folder together.** To hand someone only the results, `quotes_for_analysis.csv` is enough.
- **Other browsers than Chrome and Edge** cannot save into a folder, so they download the same folder as one `.zip`. Unzip it before use.

**Ideas for analysis outside the app**

- count or compare codes by interview question, document, or any extra column from your upload (for example region or school type);
- code co-occurrence: find text where two codes overlap;
- compare what different coders, or the AI and a person, coded in the same text.

## Planned, not built yet

- **AI theme detection:** the AI suggests themes (groups of codes) instead of individual codes.
- **Closed AI coding:** the AI applies only codes that already exist in the project.
- **Export for Stata and Excel** (`.dta`, `.xlsx`), in addition to the `.csv` copies.

## Your data

Run locally, QualiCodeR keeps your text on your own computer. The AI features use only models that run on your computer through Ollama; models that run on someone else's servers are hidden. Saved project files contain your full text and codes, so treat them like the original data and never commit them. `.gitignore` excludes `*.rds`.

## Contributing

Issues and suggestions are welcome. This is a young project, so please open an issue before sending a large change.

## Licence

To be added.

# QualicodeR

A point-and-click tool for qualitative coding, built with R and Shiny. Upload text, highlight passages, attach codes, group codes into themes, and review everything in a codebook.

<i>Status: early development. Features and file formats may change.</i>

## Install and run

```r
install.packages("pak")
pak::pak("cacostakis/QualiCodeR")
QualiCodeR::run_app()
```

Use Chrome or Edge. The Save window needs one of them; other browsers fall back to a normal download.

## What it does
1. **Upload** Word (`.docx`) or `.csv` text, or open a saved project (`.rds`) with the folder icon.
2. **Code text:** select text, choose your name under *Coder*, and add a code. Overlapping codes show darker.
3. **Codebook:** frequency, themes and all quotes per code. Click a theme to see all its quotes.
4. **Theme hierarchy:** create, rename, move and delete themes (up to three levels).
5. **Save** your work as an `.rds` project file.

You need R and these packages:

```r
r
install.packages(c("shiny", "bslib", "shinyjs", "DT", "tidyverse", "officer", "jsonlite"))
```

Then, from the folder containing qcode.R:

```r
r
shiny::runApp("qcode.R", launch.browser = TRUE)
```

## Your data

Run locally, QualiCodeR keeps your text on your own computer. Saved project files contain your full text and codes, so treat them like the original data and never commit them. `.gitignore` excludes `*.rds`.

## Contributing

Issues and suggestions are welcome. This is a young project, so please open an issue before sending a large change.

## Licence

To be added.
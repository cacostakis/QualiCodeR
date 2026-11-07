app_ui <- function() {
  
  # ________________________________________________
  # LEFT SIDEBAR
  page_sidebar(
    title = "QualiCodeR",
    theme = qc_theme(),
    useShinyjs(),                   # So we can clear the browse box
    #theme = shinythemes::shinytheme(theme = "darkly"),

    # CSS for upload input boxtext
      tags$head(                           # remove the 'file uploaded' message from browse box
    tags$style(HTML("
      #files_progress { display: none; }
      .qc-nav-bar > .sidebar-content { align-items: center; padding: 12px 6px; gap: 8px; }
      .qc-nav { width: 42px; height: 42px; padding: 0; }
      .qc-nav.active { background-color: var(--bs-primary); border-color: var(--bs-primary); color: #fff; }
      :root { --qcoder-hl-rgb: 73, 172, 87; --qcoder-hl-alpha: 0.28; }
      ::highlight(qcoder-held) { background-color: rgba(132, 208, 212, 0.40); }
          ")),
    tags$head(tags$script(src = "qcoder-assets/qcoder.js")),  # add CSS selection_js code chunk (created before UI)
  ),

    # ________________________________________________
    # NAV BAR SET UP
    sidebar = sidebar(
      width = 64, open = "always", class = "qc-nav-bar",
      nav_btn("go_upload",   "upload",      "1. Upload data"),
      nav_btn("go_step2",    "highlighter", "2. Code text"),
      nav_btn("go_codebook", "book",        "3. Codebook"),
      nav_btn("go_themes",   "sitemap",     "4. Theme hierarchy"),
      hr(),
      div(style = "display: none;", fileInput("proj_file", NULL, accept = ".rds")),   # hidden picker
      actionButton("open_project", NULL, icon = icon("folder-open"), title = "Open project (.rds)",
                    class = "qc-nav btn-outline-secondary",
                    onclick = "document.getElementById('proj_file').click();"),
      actionButton("save_project", NULL, icon = icon("download"), title = "Save project", class = "qc-nav btn-outline-secondary")
    ),

  # ________________________________________________
  # NAV-BAR PAGE 1:  UPLOAD FILES
  navset_hidden(
    id       = "page",
    nav_panel_hidden(
      value = "upload",
      h4("1. Upload files"),

      p(HTML("File type <strong>.docx</strong> is a simple upload with no inputs needed. The file will be parsed on sentence ending punctuation, and turned into a .csv output, where each row is one 'sentence' from the original text. <br>
         File type <strong>'long .csv'</strong> implies that the data has already been formated so each row is one sentence, and there is only one column of text for qualitative coding. You can upload more than one file under this option, but the text for coding must sit under the same column name, and you will be expected to select that column name for ALL files in the batch upload.<br>
         File type <strong>'wide .csv'</strong> assumes that each row is equivalent to one 'case' or interview. The file will be formated to a long .csv, and you will select the columns which are codable text, in addition to the 'case' identity column. A new .csv file will be created for each row using the case identity name from that case column.<br>
         File type <strong>'Previous project (.rds)'</strong> accepts an R .rds file that is a list consisting of two dataframes: one which stores each text dataset and metadata, and another which contains long format codes.")),
      
      # fileInput()
        # UI: inside accordion_panel("1. Upload data", value = "upload", ...)
      radioButtons(
        inputId  = "file_type",
        label    = "File type",
        choices  = c("Word (.docx)" = "docx", "Long .csv" = "csv_long", "Wide .csv" = "csv_wide"),
        selected = "docx"
        ),
      uiOutput("file_ui"),   # fileInput is rebuilt when the radio button changes
      actionButton("upload_btn", "Upload")
    ),
     
  # NAV-BAR PAGE 1:  DOCUMENT VIEWER
    nav_panel_hidden(
      value = "step2",
      h4("2. Code Text"),

      layout_sidebar(
        height  = "70vh",                      # how tall the whole panel is; adjust to taste
        sidebar = sidebar(
          position = "right",
          width    = 300,
          title    = "Codes",

          selectizeInput("coder", "Coder", choices = NULL, multiple = TRUE,
               options = list(create = TRUE, plugins = list("remove_button"),
                              placeholder = "Select or type your name")),

          textOutput("sel_preview"),
          uiOutput("focus_panel"),
          textInput("new_code", "Type a code for the text"),
          selectInput("pick_code", "Or select from existing codes", choices = character(0),
                      selectize = FALSE, size = 8),
          selectizeInput("code_themes", "Theme(s) for this code", width = "100%",
            choices = character(0), multiple = TRUE,
            options = list(create = TRUE, plugins = list("remove_button"),
                          placeholder = "Choose or type a theme")),
          textAreaInput("comment", "Comment for code", rows = 3, resize = "vertical"),
          actionButton("add_code", "Add code to selection", class = "btn-primary"),
        ),
          div(
            selectInput("active_file", NULL, choices = character(0), width = "100%"),  # pick the document here
          div(
            id    = "doc_text",
            style = "white-space: pre-wrap; line-height: 1.7;",   # keep whatever style you have now
            textOutput("doc_view")
          )
        )
      )
    ),

  # NAV-BAR PAGE 1:  CODE BOOK
    nav_panel_hidden(
        value = "codebook",
        h4("3. Code Book"),

      tags$style(HTML("
        .qc-dock { position: sticky; bottom: 0; z-index: 5; background: var(--bs-body-bg);
                   border-top: 1px solid var(--bs-border-color); padding: 8px 0; margin-top: auto;
                   box-shadow: 0 1.6rem 0 0 var(--bs-body-bg); }
        .sidebar:has(.qc-dock) > .sidebar-content { min-height: 100%; }
        .qc-sticky-head table.dataTable thead th { position: sticky; top: 0; z-index: 4; background: var(--bs-body-bg); }
      ")),
      layout_sidebar(
        height  = "75vh",                      # how tall the whole panel is; adjust to taste
        sidebar = sidebar(
          position = "right",
          width    = 400,
          title    = textOutput("quotes_header", inline = TRUE),
          uiOutput("quote_list"),
          div(class = "qc-dock d-flex gap-1",
            actionButton("q_context", "See case", icon = icon("book-open"), title = "See the quote in context"),
            actionButton("q_comment", NULL, icon = icon("comment"),   title = "Add comment"),
            actionButton("q_coder", NULL, icon = icon("user"), title = "Change coder of the selected quote(s)"),
            actionButton("q_delete",  NULL, icon = icon("trash"),     title = "Delete selected quote(s)")
          )
        ),
        div(class = "qc-sticky-head", DT::DTOutput("codebook_tbl")),
        div(class = "qc-dock d-flex gap-1 align-items-center flex-wrap",
            actionButton("t_rename", NULL, icon = icon("pen"),         title = "Rename the selected code"),
            actionButton("t_merge",  NULL, icon = icon("code-merge"),  title = "Merge the selected code into another code"),
            actionButton("t_theme",  NULL, icon = icon("tags"),        title = "Modify themes of the selected code"),
            actionButton("t_delete", NULL, icon = icon("trash"),       title = "Delete the selected code"))
      ) # end layout sidebar
      ), # end accordion_panel: Codebook

  # NAV-BAR PAGE 1:  THEME HIERARCHY
    nav_panel_hidden(
      value = "themes_panel",
      h4("4. Theme Hierarchy"),

      tags$style(HTML(".card:has(#theme_tree), .card:has(#theme_tree) > .card-body { overflow: visible; }")),
    layout_columns(
        col_widths = c(7, 5),
        card(
          card_header("Themes"),
          DT::DTOutput("theme_tree")
        ),
        card(
          card_header("Edit theme"),
          p(class = "text-muted small",
            "Click a theme row to edit it. 'New theme' always creates a top-level theme. Up to 3 levels."),
          textInput("th_name", "Theme name"),
          selectInput("th_parent", "Move under", choices = c("(top level)" = "0")),
          div(class = "d-flex gap-1 flex-wrap",
            actionButton("th_new",    "New theme", icon = icon("plus")),
            actionButton("th_rename", "Rename",    icon = icon("pen")),
            actionButton("th_move",   "Move",      icon = icon("sitemap")),
            actionButton("th_delete", "Delete",    icon = icon("trash")))
        )
      )
    ) # end accordion_panel: Theme hierarchy
    ) # end accordion layout
) # end UI
}

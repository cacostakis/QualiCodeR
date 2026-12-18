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
          ")),
    # the "?v=" part changes whenever qcoder.js is edited, so the browser never keeps using an old copy
    tags$head(tags$script(src = paste0("qcoder-assets/qcoder.js?v=", as.integer(
      file.mtime(system.file("www", "qcoder.js", package = "QualiCodeR")))))),
  ),

    # ________________________________________________
    # NAV BAR SET UP
    sidebar = sidebar(
      width = 64, open = "always", class = "qc-nav-bar",
      nav_btn("go_upload",   "upload",      "1. Upload data"),
      nav_btn("go_step2",    "highlighter", "2. Code text"),
      nav_btn("go_codebook", "book",        "3. Codebook"),
      nav_btn("go_ai",       "robot",       "4. AI open coding"),
      hr(),
      # light / dark switch. Starts dark; the browser remembers your choice (see qcoder.js)
      div(class = "qc-mode-switch", title = "Switch between light and dark", input_dark_mode(id = "color_mode", mode = "dark")),
      hr(),
      div(style = "display: none;", fileInput("proj_file", NULL, accept = ".rds")),   # hidden picker
      actionButton("open_project", NULL, icon = icon("folder-open"), title = "Open a saved project: choose project.rds in the project folder, or an older single .rds file",
                    class = "qc-nav btn-outline-secondary",
                    onclick = "document.getElementById('proj_file').click();"),
      actionButton("save_project", NULL, icon = icon("download"), title = "Save project (writes a project folder)", class = "qc-nav btn-outline-secondary")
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
         <strong>To open a saved project</strong>, do not upload it here: click the folder icon in the strip on the left and choose the project file. That is <strong>project.rds</strong> inside a project folder, or a single <strong>.rds</strong> file saved by an older version of the app.")),
      
      # Two fold-outs, only ONE open at a time (uploading is open at the start)
      accordion(
        id = "upload_side", multiple = FALSE, open = "Upload files",
        accordion_panel(
          "Upload files", icon = icon("file-arrow-up"),
          radioButtons(
            inputId  = "file_type",
            label    = "File type",
            choices  = c("Word (.docx)" = "docx", "Long .csv" = "csv_long", "Wide .csv" = "csv_wide"),
            selected = "docx"
            ),
          uiOutput("file_ui"),   # fileInput is rebuilt when the radio button changes
          actionButton("upload_btn", "Upload")
        ),
        accordion_panel(
          "Interview questionnaires (optional)", icon = icon("circle-question"),
          questions_ui()                       # interview questionnaires (R/questions.R)
        )
      )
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
          title    = "Selected text",

          textOutput("sel_preview"),             # what is selected: used by both parts below

          # Two fold-outs, only ONE open at a time. Coding is open at the start; to mark interview
          # questions you open the first one (which closes coding).
          accordion(
            id = "code_side", multiple = FALSE, open = "Code the text",
            accordion_panel(
              "Interview questions", icon = icon("circle-question"),
              questions_mark_ui()                  # mark interview questions in this document (R/questions.R)
            ),
            accordion_panel(
              "Code the text", icon = icon("highlighter"),

          selectizeInput("coder", "Coder", choices = NULL, multiple = TRUE,
               options = list(create = TRUE, plugins = list("remove_button"),
                              placeholder = "Select or type your name")),

          uiOutput("focus_panel"),
          textInput("new_code", "Type a code for the text"),
          selectInput("pick_code", "Or select from existing codes", choices = character(0),
                      selectize = FALSE, size = 8),
          selectizeInput("code_themes", "Theme(s) for this code", width = "100%",
            choices = character(0), multiple = TRUE,
            options = list(create = TRUE, plugins = list("remove_button"),
                          placeholder = "Choose or type a theme")),
          textAreaInput("comment", "Comment for code", rows = 3, resize = "vertical"),
          actionButton("add_code", "Add code to selection", class = "btn-primary")
            )   # end "Code the text"
          )     # end the two fold-outs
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
        #codebook_tbl table.dataTable tbody tr.selected > * { box-shadow: inset 0 0 0 9999px rgba(73, 172, 87, 0.22) !important; color: inherit !important; }
      ")),

      layout_sidebar(
        height  = "75vh",                      # how tall the whole panel is; adjust to taste
        sidebar = sidebar(
          position = "right",
          width    = 400,
          resizable = TRUE,                      # drag its left edge to make the quotes wider or narrower
          title    = textOutput("quotes_header", inline = TRUE),
          uiOutput("definition_box"),
          uiOutput("quote_list"),
          div(class = "qc-dock d-flex gap-1",
            actionButton("q_accept",  NULL, icon = icon("check"),     title = "Accept the selected unreviewed quote(s)"),
            actionButton("q_context", NULL, icon = icon("book-open"), title = "See the quote in context"),
            actionButton("q_span", NULL, icon = icon("left-right"), title = "Adjust where the selected quote starts and ends"),
            actionButton("q_comment", NULL, icon = icon("comment"),   title = "Add comment"),
            actionButton("q_recode", NULL, icon = icon("tag"), title = "Change the code of the selected quote(s)"),
            actionButton("q_coder", NULL, icon = icon("user"), title = "Change coder of the selected quote(s)"),
            actionButton("q_delete",  NULL, icon = icon("trash"),     title = "Delete selected quote(s)")
          )
        ),
        # Filters: ONE bar. The "Filters" button opens and closes the boxes; the bar says which filters are on.
        # The filters choose which QUOTES count. Leave a box empty to include everything.
        div(class = "d-flex gap-2 align-items-center flex-wrap mb-1",
            tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-bs-toggle` = "collapse",
                        `data-bs-target` = "#cb_filters", icon("filter"), " Filters"),
            uiOutput("cb_filter_note", inline = TRUE)),
        div(id = "cb_filters", class = "collapse",
          div(class = "d-flex gap-2 flex-wrap align-items-end border rounded px-2 pt-2 mb-2",
            div(style = "flex: 1; min-width: 220px;",
                selectizeInput("cb_coder", "Filter by coder", choices = NULL, multiple = TRUE, width = "100%",
                               options = list(plugins = list("remove_button"), placeholder = "All coders"))),
            div(style = "flex: 1; min-width: 220px;",
                selectizeInput("cb_status", "Filter by status", multiple = TRUE, width = "100%",
                               choices = c("Accepted" = "accepted", "Unreviewed" = "unreviewed"),
                               options = list(plugins = list("remove_button"), placeholder = "Accepted and unreviewed"))),
            div(style = "flex: 1; min-width: 220px;",
                selectizeInput("cb_doc", "Filter by document", choices = NULL, multiple = TRUE, width = "100%",
                               options = list(plugins = list("remove_button"), placeholder = "All documents"))),
            div(style = "flex: 1; min-width: 220px;",
                selectizeInput("cb_question", "Filter by interview question", choices = NULL, multiple = TRUE, width = "100%",
                               options = list(plugins = list("remove_button"), placeholder = "All questions"))),
            div(style = "flex: 1; min-width: 220px;",
                textInput("cb_search", "Search codes and quotes", width = "100%", placeholder = "Type a word or phrase")),
            div(style = "flex: 1; min-width: 220px;",
                checkboxInput("cb_comment", "Only quotes with a comment", value = FALSE)))),
        div(class = "qc-sticky-head", DT::DTOutput("codebook_tbl")),
        div(class = "qc-dock d-flex gap-1 align-items-center flex-wrap",
            actionButton("t_rename",   NULL, icon = icon("pen"),         title = "Rename the selected code or theme"),
            actionButton("t_merge",    NULL, icon = icon("code-merge"),  title = "Merge the selected code or theme into another"),
            actionButton("t_theme",    NULL, icon = icon("sitemap"),     title = "Move the selected code or theme under another theme"),
            actionButton("t_addtheme", NULL, icon = icon("folder-plus"), title = "Add a theme"),
            actionButton("t_delete",   NULL, icon = icon("trash"),       title = "Delete the selected code or theme"))
      ) # end layout sidebar
), # end accordion_panel: Codebook

      ai_page_ui()                            # 4. AI open coding page (R/ai_page.R)    ) # end accordion layout
    ) # end UI
  )
} # end app_ui function

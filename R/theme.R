# IPA colours (dark), Georgia headings / Arial body. Called once when the app UI is built.
qc_theme <- function() bs_theme(
  version      = 5,
  bg           = "#21212A",     # near-black page
  fg           = "#F2F2F2",     # IPA light gray text
  primary      = "#49ac57",     # IPA green
  secondary    = "#c9c9c8",     # IPA dark gray (default buttons)
  success      = "#84d0d4",     # IPA light blue
  info         = "#2b4085",     # IPA dark blue
  warning      = "#f26529",     # IPA red-orange
  danger       = "#cf4729",
  base_font    = font_collection("Arial", "Helvetica", "sans-serif"),
  heading_font = font_collection("Georgia", "Times New Roman", "serif")
) |>
  bs_add_variables(
    "link-color"                = "#84d0d4",
    "card-bg"                   = "#2b2b34",
    "card-cap-bg"               = "#404048",                          
    "modal-content-bg"          = "#2b2b34",
    "modal-header-border-color" = "#404048",
    "table-border-color"        = "#404048"
  ) |>
  bs_add_rules("
    .navbar-brand, .accordion-button, .card-header { font-family: Georgia, 'Times New Roman', serif; }
    .accordion-button:not(.collapsed)::after { filter: brightness(0) invert(1); }
  ")

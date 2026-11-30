# The look of the app: LIGHT and DARK mode, in the colours and fonts of IPA's data site
# (data.poverty-action.org). Called once when the app UI is built.
#
# How the two modes work: the theme below is the LIGHT one. The switch in the icon strip sets
# data-bs-theme="dark" on the page, and the rules in qc_theme_rules() then swap the colours.
# Colours that are special to this app (text highlights, cautions, the AI code box ...) are the
# "--qcoder-..." values in qc_theme_rules(): one value for light, one for dark. Change them there.
#
# Fonts: Gelasio (headings) and Arimo (text), downloaded once from Google Fonts and then kept on this
# computer. If they cannot be downloaded (no internet), the app uses Georgia and Arial instead.
qc_theme <- function() {
  make <- function(base, heading) {
    bs_theme(
      version      = 5,
      bg           = "#ffffff",
      fg           = "#414042",     # IPA dark grey text
      primary      = "#49ac57",     # IPA green
      secondary    = "#707073",
      success      = "#155240",     # IPA dark green
      info         = "#5566b0",
      warning      = "#fc9757",
      danger       = "#c8420a",
      base_font    = base,
      heading_font = heading,
      "link-color" = "#2b4085"      # IPA dark blue
    ) |>
      bs_add_rules(qc_theme_rules())
  }
  plain <- make(font_collection("Arial", "Helvetica", "sans-serif"),
                font_collection("Georgia", "Times New Roman", "serif"))
  tryCatch({
    th <- make(font_collection(font_google("Arimo",   wght = c(400, 700), local = TRUE), "Arial", "Helvetica", "sans-serif"),
               font_collection(font_google("Gelasio", wght = 700,         local = TRUE), "Georgia", "Times New Roman", "serif"))
    bs_theme_dependencies(th)       # builds the style sheet now, so a failed font download is noticed here
    th
  }, error = function(e) plain)
}

qc_theme_rules <- function() "
  .navbar-brand, .accordion-button, .card-header { font-family: $headings-font-family; }

  /* ---------- colours special to this app: LIGHT ---------- */
  :root, [data-bs-theme='light'] {
    --qcoder-warn: #c8420a;                 /* cautions, the word 'unreviewed' */
    --qcoder-accent: #2b4085;               /* the code box on AI review cards */
    --qcoder-accent-bg: rgba(43, 64, 133, 0.08);
    --qcoder-accent-fg: #1c2a57;
    --qcoder-q: #5b3fd6;                    /* interview question labels */
    --qcoder-badge-bg: #dedee0;             /* code blocks that are not selected */
    --qcoder-badge-fg: #2b2b34;
    /* text highlights in the document: colour (red, green, blue) and strength (0 to 1) */
    --qcoder-hl-rgb: 73, 172, 87;     --qcoder-hl-alpha: 0.30;     /* your codes and accepted codes: green */
    --qcoder-ai-rgb: 242, 101, 41;    --qcoder-ai-alpha: 0.30;     /* unreviewed AI codes: orange */
    --qcoder-q-rgb: 110, 80, 230;     --qcoder-q-alpha: 0.26;      /* marked interview questions: violet */
    --qcoder-none-rgb: 110, 110, 110; --qcoder-none-alpha: 0.20;   /* marked 'not under any question': grey */
    --qcoder-held-rgb: 43, 64, 133;   --qcoder-held-alpha: 0.22;   /* the text you have selected: blue */
  }

  /* ---------- DARK mode ---------- */
  [data-bs-theme='dark'] {
    --bs-body-bg: #151515;            --bs-body-bg-rgb: 21, 21, 21;
    --bs-body-color: #f8f8f8;         --bs-body-color-rgb: 248, 248, 248;
    --bs-emphasis-color: #ffffff;     --bs-emphasis-color-rgb: 255, 255, 255;
    --bs-secondary-color: rgba(248, 248, 248, 0.72);
    --bs-secondary-bg: #2a2a2d;       --bs-tertiary-bg: #202022;
    --bs-border-color: #3d3d41;       --bs-border-color-translucent: rgba(255, 255, 255, 0.16);
    --bs-link-color: #f26529;         --bs-link-color-rgb: 242, 101, 41;       /* IPA orange */
    --bs-link-hover-color: #f58a5d;   --bs-link-hover-color-rgb: 245, 138, 93;

    --qcoder-warn: #f26529;
    --qcoder-accent: #84d0d4;
    --qcoder-accent-bg: rgba(132, 208, 212, 0.16);
    --qcoder-accent-fg: #ffffff;
    --qcoder-q: #b9a3ff;
    --qcoder-badge-bg: #c9c9c8;
    --qcoder-badge-fg: #2b2b34;
    --qcoder-hl-rgb: 73, 172, 87;     --qcoder-hl-alpha: 0.28;
    --qcoder-ai-rgb: 242, 101, 41;    --qcoder-ai-alpha: 0.28;
    --qcoder-q-rgb: 150, 120, 255;    --qcoder-q-alpha: 0.35;
    --qcoder-none-rgb: 160, 160, 160; --qcoder-none-alpha: 0.28;
    --qcoder-held-rgb: 132, 208, 212; --qcoder-held-alpha: 0.40;
  }
  [data-bs-theme='dark'] .card  { --bs-card-bg: #1d1d1f; --bs-card-cap-bg: #262628; }
  [data-bs-theme='dark'] .modal { --bs-modal-bg: #1d1d1f; --bs-modal-header-border-color: #3d3d41; --bs-modal-footer-border-color: #3d3d41; }
  [data-bs-theme='dark'] .accordion-button:not(.collapsed)::after { filter: brightness(0) invert(1); }
  /* grey outline buttons (the icon strip) need lighter grey to be readable on the dark page */
  [data-bs-theme='dark'] .btn-outline-secondary { --bs-btn-color: #c2c2c4; --bs-btn-border-color: #707073; }

  /* the light / dark switch in the icon strip */
  .qc-mode-switch { display: flex; justify-content: center; }
"

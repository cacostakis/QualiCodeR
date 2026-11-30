# Theme hierarchy objects
# ---- theme helpers (used by the theme buttons in the Codebook) ----
# Work on the themes table (theme_id, theme, parent_id): one parent per theme, up to 3 levels
th_depth <- function(th, id) {                       # top level = 1
  d <- 1L; p <- th$parent_id[th$theme_id == id]
  while (length(p) == 1 && !is.na(p)) { d <- d + 1L; p <- th$parent_id[th$theme_id == p] }
  d
}
th_descendants <- function(th, id) {
  out <- integer(); frontier <- id
  repeat {
    kids <- th$theme_id[!is.na(th$parent_id) & th$parent_id %in% frontier]
    if (length(kids) == 0) break
    out <- c(out, kids); frontier <- kids
  }
  out
}
th_height <- function(th, id) {                      # levels below this theme (0 = no sub-themes)
  h <- 0L; frontier <- id
  repeat {
    kids <- th$theme_id[!is.na(th$parent_id) & th$parent_id %in% frontier]
    if (length(kids) == 0) break
    h <- h + 1L; frontier <- kids
  }
  h
}
th_valid_parents <- function(th, id) {               # where this theme may move to
  bad <- c(id, th_descendants(th, id))
  cand <- th$theme_id[!th$theme_id %in% bad]
  cand[vapply(cand, function(p) th_depth(th, p) + 1L + th_height(th, id) <= 3L, logical(1))]
}
th_path <- function(th, id) {                        # "Barriers > Trust"
  nm <- character()
  while (length(id) == 1 && !is.na(id)) {
    nm <- c(th$theme[th$theme_id == id], nm); id <- th$parent_id[th$theme_id == id]
  }
  paste(nm, collapse = " > ")
}


# Is this a usable theme name? (non-empty, and not already used in any capitalisation)
# Called from inside the server, so it finds `store` from the calling code.
th_name_ok <- function(nm, except = NULL) {
  store <- get("store", envir = parent.frame())
  if (!nzchar(nm)) {
    shiny::showNotification("Type a theme name first.", type = "warning"); return(FALSE)
  }
  used <- tolower(store$themes$theme[!store$themes$theme_id %in% except])
  if (tolower(nm) %in% used) {
    shiny::showNotification(paste0("A theme called '", nm, "' already exists."), type = "warning")
    return(FALSE)
  }
  TRUE
}


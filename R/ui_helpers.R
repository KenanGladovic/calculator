# Fælles byggeklodser til beregnersider ------------------------------------------

calc_page <- function(ns, inputs, note_ids = character(), plot = TRUE, intro = NULL) {
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(width = 330, open = "always", inputs),
    if (!is.null(intro)) tags$p(class = "page-intro", intro),
    result_area(ns, plot),
    formula_panel(note_ids)
  )
}

# Tekstfelt til tal (brøker og udtryk tilladt)
num_input <- function(id, label, value = "", placeholder = NULL) {
  textInput(id, label, value = value, placeholder = placeholder)
}

# Parameterfelter til en fordeling
dist_param_inputs <- function(ns, spec) {
  lapply(names(spec$params), function(nm) {
    p <- spec$params[[nm]]
    num_input(ns(paste0("par_", nm)), p$label, p$default)
  })
}

read_dist_params <- function(input, spec) {
  raw <- lapply(names(spec$params), function(nm) {
    v <- input[[paste0("par_", nm)]]
    if (is.null(v)) spec$params[[nm]]$default else v
  })
  names(raw) <- names(spec$params)
  raw
}

opt_num <- function(txt, what) {
  if (is.null(txt) || !nzchar(trimws(txt))) NA else parse_num(txt, what)
}

# Kort påmindelse. Alle inputregler står samlet på startsiden.
input_hint <- tags$p(class = "input-hint", "Brøker og udtryk virker, fx 1/3. Alle inputregler står under Start.")

# Sektion i sidepanelet, der kan foldes sammen. Valgfrie felter ligger i lukkede sektioner,
# så siden ikke virker rodet, men de er ét klik væk.
input_section <- function(title, ..., open = TRUE, hint = NULL) {
  tags$details(class = "input-section", open = if (open) NA,
    tags$summary(tags$span(class = "input-section-title", title),
                 if (!is.null(hint)) tags$span(class = "input-section-hint", hint)),
    tags$div(class = "input-section-body", ...)
  )
}

# Parametre skrevet som "lambda = 2, alpha = 3" -> list(lambda = 2, alpha = 3)
parse_consts <- function(text) {
  text <- trimws(text %||% "")
  if (!nzchar(text)) return(list())
  parts <- trimws(strsplit(text, if (grepl(";", text, fixed = TRUE)) ";" else ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  out <- list()
  for (p in parts) {
    kv <- trimws(strsplit(p, "=", fixed = TRUE)[[1]])
    if (length(kv) != 2 || !grepl("^[A-Za-z][A-Za-z0-9_]*$", kv[1])) {
      stop(sprintf("Parametre skrives som navn = værdi, fx lambda = 2. Kan ikke læse '%s'.", p), call. = FALSE)
    }
    if (kv[1] %in% c("x", "y", "c")) stop(sprintf("'%s' kan ikke bruges som parameternavn.", kv[1]), call. = FALSE)
    out[[kv[1]]] <- parse_num(kv[2], kv[1])
  }
  out
}

# Tal der må bruge parametrene, fx grænsen "theta"
parse_num_c <- function(text, what, consts = list()) {
  if (!length(consts)) return(parse_num(text, what))
  text <- gsub(",", ".", trimws(text), fixed = TRUE)
  e <- tryCatch(parse_safe(text, names(consts)), error = function(err) stop(sprintf("%s: %s", what, conditionMessage(err)), call. = FALSE))
  v <- eval(e, list2env(consts, parent = baseenv()))
  if (!is.numeric(v) || length(v) != 1 || is.na(v)) stop(sprintf("%s skal være ét tal.", what), call. = FALSE)
  v
}

opt_num_c <- function(txt, what, consts = list()) {
  if (is.null(txt) || !nzchar(trimws(txt))) NA else parse_num_c(txt, what, consts)
}

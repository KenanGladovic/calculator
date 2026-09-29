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

input_hint <- tags$p(class = "input-hint",
  "Felterne tager brøker og udtryk, fx 1/3, 0.2^2 eller choose(5,2)/32.")

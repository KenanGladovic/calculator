# Fælles byggeklodser til beregnersider ------------------------------------------

calc_page <- function(ns, inputs, note_ids = character(), plot = TRUE, intro = NULL, plot_open = FALSE) {
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(width = 330, open = "always", inputs),
    if (!is.null(intro)) tags$p(class = "page-intro", intro),
    result_area(ns, plot, plot_open),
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

# Interval skrevet som en ulighed: [ a ] [≤] X [<] [ b ]. Tegnene skifter ved klik (www/app.js).
# Inputs: a, b, a_op og b_op ("le" eller "lt").
interval_row_ui <- function(ns, a = "", b = "", a_op = "le", b_op = "le", var = "X") {
  ops <- c("≤" = "le", "<" = "lt")
  tags$div(class = "form-group interval",
    tags$label(class = "control-label", `for` = ns("a"), "Interval"),
    tags$div(class = "interval-row",
      tags$div(class = "iv-num", num_input(ns("a"), NULL, a, placeholder = "a")),
      tags$div(class = "iv-op", selectInput(ns("a_op"), NULL, ops, selected = a_op, selectize = FALSE, width = "40px")),
      tags$span(class = "interval-x", var),
      tags$div(class = "iv-op", selectInput(ns("b_op"), NULL, ops, selected = b_op, selectize = FALSE, width = "40px")),
      tags$div(class = "iv-num", num_input(ns("b"), NULL, b, placeholder = "b"))))
}

# Spørgsmål som rækker ----------------------------------------------------------------
# Brugeren tilføjer kun de spørgsmål, opgaven stiller ("+ Tilføj spørgsmål"), og fjerner
# dem med ×. types er en navngiven liste: værdi -> list(label, a = c(forled, eksempel),
# b = c(forled, eksempel) eller NULL). Forled og eksempel skifter med typen (www/app.js).
q_row <- function(ns, i, types, type = names(types)[1], a = "", b = "") {
  sel <- ns(paste0("qtype", i))
  opts <- lapply(names(types), function(k) {
    t <- types[[k]]
    tags$option(value = k, selected = if (k == type) NA,
                `data-pa` = t$a[1], `data-pha` = t$a[2],
                `data-pb` = if (is.null(t$b)) "" else t$b[1], `data-phb` = if (is.null(t$b)) "" else t$b[2], t$label)
  })
  t0 <- types[[type]]
  field <- function(key, pre, ph, val, hidden = FALSE) {
    tags$div(class = "q-field", `data-field` = key, hidden = if (hidden) NA,
      tags$span(class = "q-pre", pre),
      tags$input(id = ns(paste0("q", key, i)), type = "text", class = "form-control shiny-input-text",
                 value = val, placeholder = ph, `aria-label` = pre))
  }
  tags$div(id = ns(paste0("qrow", i)), class = "q-row",
    tags$div(class = "q-top",
      tags$select(id = sel, class = "form-select q-type", `aria-label` = sprintf("Spørgsmål %d", i), opts),
      tags$button(id = ns(paste0("qrm", i)), type = "button", class = "btn action-button fact-rm",
                  `aria-label` = sprintf("Fjern spørgsmål %d", i), title = "Fjern", "×")),
    field("a", t0$a[1], t0$a[2], a),
    field("b", if (is.null(t0$b)) "" else t0$b[1], if (is.null(t0$b)) "" else t0$b[2], b, hidden = is.null(t0$b)))
}

question_rows_ui <- function(ns, types, defaults = list(), hint = NULL) {
  tagList(
    tags$div(id = ns("questions"), class = "q-rows",
      lapply(seq_along(defaults), function(i) q_row(ns, i, types, defaults[[i]]$type, defaults[[i]]$a %||% "", defaults[[i]]$b %||% ""))),
    actionButton(ns("qadd"), "+ Tilføj spørgsmål", class = "btn-sm btn-outline-primary fact-add"),
    if (!is.null(hint)) tags$p(class = "input-hint", hint))
}

# Returnerer en reaktiv liste af list(type, a, b) for de rækker, der står på siden
question_rows_server <- function(input, session, types, n_default = 0) {
  ns <- session$ns
  rows <- reactiveVal(seq_len(n_default))
  watch_rm <- function(i) {
    force(i)
    observeEvent(input[[paste0("qrm", i)]], {
      removeUI(paste0("#", ns(paste0("qrow", i))))
      rows(setdiff(rows(), i))
    }, ignoreInit = TRUE, once = TRUE)
  }
  for (i in seq_len(n_default)) watch_rm(i)
  n_made <- n_default
  observeEvent(input$qadd, {
    n_made <<- n_made + 1
    insertUI(paste0("#", ns("questions")), "beforeEnd", q_row(ns, n_made, types))
    rows(c(rows(), n_made))
    watch_rm(n_made)
  })
  reactive(lapply(rows(), function(i) {
    type <- input[[paste0("qtype", i)]] %||% names(types)[1]
    list(type = type, a = input[[paste0("qa", i)]] %||% "", b = if (is.null(types[[type]]$b)) "" else input[[paste0("qb", i)]] %||% "")
  }))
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

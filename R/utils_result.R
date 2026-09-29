# Resultat-objekt --------------------------------------------------------------
#
# Alle solvers returnerer det samme format, så UI'et kan vise dem ens:
#   answers: svar, hver med label (TeX) og value (tal)
#   steps:   mellemregninger i rækkefølge, hver med tekst og evt. TeX
#   code:    R-kode der giver samme resultat
#   table:   valgfri data.frame
#   plot:    valgfri funktion uden argumenter der tegner et plot
#   notes:   valgfrie bemærkninger (fx faldgruber)

answer <- function(label, value, exact = TRUE) {
  list(label = label, value = value, exact = exact)
}

step <- function(text, tex = NULL) list(text = text, tex = tex)

new_result <- function(answers, steps, code = NULL, table = NULL,
                       plot = NULL, notes = NULL) {
  structure(list(answers = answers, steps = steps, code = code,
                 table = table, plot = plot, notes = notes),
            class = "calc_result")
}

value_of <- function(res, i = 1) res$answers[[i]]$value

# Visning ------------------------------------------------------------------------

answer_tag <- function(a) {
  v <- a$value
  rhs <- if (is.numeric(v)) {
    fr <- if (isTRUE(a$exact)) frac_tex(v) else NULL
    rel <- if (isTRUE(all.equal(signif(v, DIGITS), v, tolerance = 1e-14))) "=" else "\\approx"
    if (is.null(fr)) fmt(v) else paste(fr, rel, fmt(v))
  } else as.character(v)
  tags$div(class = "answer", sprintf("\\(%s = %s\\)", a$label, rhs))
}

steps_tag <- function(steps) {
  tags$ol(class = "steps", lapply(steps, function(s) {
    tags$li(
      if (!is.null(s$text)) tags$span(class = "step-text", s$text),
      if (!is.null(s$tex)) tags$div(class = "step-math", sprintf("\\[%s\\]", s$tex))
    )
  }))
}

table_tag <- function(df) {
  if (is.null(df)) return(NULL)
  head <- tags$tr(lapply(names(df), function(n) tags$th(HTML(n))))
  rows <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(lapply(df[i, , drop = FALSE], function(v) {
      tags$td(if (is.numeric(v)) fmt_txt(v) else as.character(v))
    }))
  })
  tags$div(class = "table-wrap", tags$table(class = "calc-table", tags$thead(head), tags$tbody(rows)))
}

code_tag <- function(code) {
  if (is.null(code)) return(NULL)
  tags$details(class = "r-code",
    tags$summary("R-kode"),
    tags$div(class = "code-box",
      tags$button(type = "button", class = "copy-code", "Kopiér"),
      tags$pre(tags$code(paste(code, collapse = "\n")))
    )
  )
}

render_calc <- function(res) {
  if (inherits(res, "calc_error")) {
    return(tags$div(class = "result-error", tags$strong("Tjek input: "), res$message))
  }
  tags$div(class = "result",
    tags$div(class = "answers", lapply(res$answers, answer_tag)),
    if (length(res$notes)) tags$div(class = "calc-notes", lapply(res$notes, tags$p)),
    tags$h3(class = "steps-title", "Mellemregninger"),
    steps_tag(res$steps),
    tags$button(type = "button", class = "btn btn-sm btn-outline-primary next-step", "Vis næste trin")
  )
}

# Tabeller og R-kode vises under plottet
render_extra <- function(res) {
  if (inherits(res, "calc_error")) return(NULL)
  tags$div(class = "result-extra",
    table_tag(res$table),
    lapply(res$extra, function(t) tagList(tags$h3(class = "steps-title", t$title), table_tag(t$df))),
    code_tag(res$code)
  )
}

# Kør en solver og fang fejl som en pæn besked
safe_solve <- function(expr) {
  tryCatch(expr, error = function(e) {
    structure(list(message = conditionMessage(e)), class = "calc_error")
  })
}

# Kobler et reaktivt resultat til output "res" og "plot" i et modul
bind_result <- function(output, res) {
  output$res <- renderUI(render_calc(res()))
  output$extra <- renderUI(render_extra(res()))
  output$plot <- renderPlot({
    r <- res()
    req(!inherits(r, "calc_error"), is.function(r$plot))
    op <- par(mar = c(4, 4, 1, 1), family = "sans", col.axis = "#4A5568", col.lab = "#1D2330")
    on.exit(par(op))
    r$plot()
  }, height = 260, res = 96)
}

result_area <- function(ns, plot = TRUE) {
  tags$div(class = "paper",
    uiOutput(ns("res")),
    if (plot) plotOutput(ns("plot"), height = "260px"),
    uiOutput(ns("extra"))
  )
}

# Farver til plots (matcher app.css)
COL_INK <- "#1F3A8A"
COL_RED <- "#C73E48"
COL_GRID <- "#DCE4EE"
COL_FILL <- "#BFCBEA"

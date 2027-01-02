# Resultat-objekt --------------------------------------------------------------
#
# Alle solvers returnerer det samme format, så UI'et kan vise dem ens:
#   answers: svar, hver med label (TeX) og value (tal)
#   steps:   mellemregninger i rækkefølge, hver med tekst og evt. TeX
#   code:    R-kode der giver samme resultat
#   table:   valgfri data.frame
#   plot:    valgfri funktion uden argumenter der tegner et plot
#   plot_caption: valgfri tekst (afsnit) der forklarer plottet. \( \) giver matematik
#   notes:   valgfrie bemærkninger (fx faldgruber)
#   main:    (sættes efter new_result) nummeret på hovedsvaret, hvis det ikke er det første. 0 = intet hovedsvar
#   table_caption: (sættes efter new_result) kort forklaring vist over tabellen

# exact_tex: valgfri eksakt form i TeX, fx "e^{-8} - e^{-20}", vist før decimaltallet
# rel: tegnet mellem label og værdi, fx "\\sim" i "Y ~ Exponential(4)"
answer <- function(label, value, exact = TRUE, exact_tex = NULL, rel = "=") {
  list(label = label, value = value, exact = exact, exact_tex = exact_tex, rel = rel)
}

# table: valgfri tabel i selve trinnet (fx alle celler ved uafhængighed). fold = TRUE: tabellen er sammenklappelig.
# Felterne kommer kun med, når de bruges, så almindelige trin er list(text, tex) som før
# paper: boksen "Write this on paper", list(intro, lines = list(list(text, tex, why), ...)). text (valgfri) står over
# formlen, why vises sammenklappet. Fælles for alle sider (Joint PDF, Estimatorer og MLE)
# sub: en sammenklappet gruppe af trin, list(summary, steps), fx varians og MSE på Estimatorer.
# Den vises under trinnets tekst og formel. figure (sættes som s$figure): en SVG-streng, der vises under formlen
# heading: en overskrift over trinnet, fx "Expected value and variance" efter en lang udregning
step <- function(text, tex = NULL, table = NULL, fold = FALSE, paper = NULL, sub = NULL, heading = NULL) {
  s <- list(text = text, tex = tex)
  if (!is.null(heading)) s$heading <- heading
  if (!is.null(table)) s$table <- table
  if (isTRUE(fold)) s$fold <- TRUE
  if (!is.null(paper)) s$paper <- paper
  if (!is.null(sub)) s$sub <- sub
  s
}

new_result <- function(answers, steps, code = NULL, table = NULL,
                       plot = NULL, notes = NULL, plot_caption = NULL) {
  structure(list(answers = answers, steps = steps, code = code,
                 table = table, plot = plot, notes = notes, plot_caption = plot_caption),
            class = "calc_result")
}

# Visning ------------------------------------------------------------------------

# Svaret som TeX: label, tegn og værdi, som brøk ≈ decimaltal når det er muligt
answer_tex <- function(a) {
  v <- a$value
  rhs <- if (is.numeric(v) && !is.null(a$exact_tex)) {
    if (identical(a$exact_tex, fmt(v))) a$exact_tex else paste(a$exact_tex, "\\approx", fmt(v))
  } else if (is.numeric(v)) {
    fr <- if (isTRUE(a$exact)) frac_tex(v) else NULL
    rel <- if (isTRUE(all.equal(signif(v, DIGITS), v, tolerance = 1e-14))) "=" else "\\approx"
    if (is.null(fr)) fmt(v) else paste(fr, rel, fmt(v))
  } else as.character(v)
  paste(a$label, if (is.null(a$rel)) "=" else a$rel, rhs)
}
answer_tag <- function(a, main = FALSE) {
  tags$div(class = if (main) "answer answer-main" else "answer", sprintf("\\(%s\\)", answer_tex(a)))
}

steps_tag <- function(steps, cls = "steps") {
  tags$ol(class = cls, lapply(steps, function(s) {
    tags$li(
      if (!is.null(s$paper)) paper_tag(s$paper),
      if (!is.null(s$heading)) tags$strong(class = "step-heading", s$heading),
      # see: trinnet begynder med "See Q3", som er et link til det afsnit
      if (!is.null(s$see)) tags$span(class = "step-text", section_link(s$see, sub("^(See Q\\d+).*$", "\\1", s$text)), sub("^See Q\\d+", "", s$text))
      else if (!is.null(s$text)) tags$span(class = "step-text", s$text),
      if (!is.null(s$tex)) tags$div(class = "step-math", sprintf("\\[%s\\]", s$tex)),
      # figure: lille SVG lavet af solveren (ingen brugertekst), fx arealet under PDF'en på Egen tæthed
      if (!is.null(s$figure)) tags$div(class = "step-figure", HTML(s$figure)),
      # code (sættes som s$code, med s$code_title): en egen kodeblok i trinnet, fx tjekket uden simulering
      # Står titlen allerede som overskrift over trinnet, hedder blokken bare "R code"
      if (!is.null(s$code)) code_tag(s$code, open = TRUE,
                                     title = if (identical(s$heading, s$code_title)) "R code" else s$code_title %||% "R code"),
      # sub står under trinnets formel, så en foldet gruppe hører til trinnet over den
      if (!is.null(s$sub)) tags$details(class = "step-sub", tags$summary(s$sub$summary), steps_tag(s$sub$steps, "steps-sub")),
      if (!is.null(s$table)) {
        if (isTRUE(s$fold)) tags$details(class = "step-table", tags$summary(sprintf("Show all %d rows", nrow(s$table))),
                                         table_tag(s$table))
        else table_tag(s$table)
      }
    )
  }))
}

paper_tag <- function(p) {
  tags$div(class = "paper-box",
    tags$strong(class = "paper-title", "Write this on paper"),
    if (!is.null(p$intro)) tags$p(class = "paper-intro", p$intro),
    lapply(p$lines, function(l) tags$div(class = "paper-line",
      if (!is.null(l[["text"]])) tags$p(class = "paper-text", l[["text"]]),
      # [[ ]] og ikke $: l$tex ville matche l$text delvist på en linje med kun tekst
      if (!is.null(l[["tex"]])) tags$div(class = "step-math", sprintf("\\[%s\\]", l[["tex"]])),
      if (!is.null(l[["why"]]) && !is.na(l[["why"]])) tags$details(class = "paper-why", tags$summary("Why?"), tags$p(l[["why"]])))))
}

table_tag <- function(df) {
  if (is.null(df)) return(NULL)
  head <- tags$tr(lapply(names(df), function(n) tags$th(HTML(n))))
  rows <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(lapply(df[i, , drop = FALSE], function(v) {
      tags$td(if (is.numeric(v)) fmt_txt(v) else as.character(v))
    }))
  })
  # attr(df, "align") <- "left": celler med tekst (fx "begge: P(A ∩ B) = 0.1") venstrestilles
  # attr(df, "margins") <- TRUE: sidste søjle og række er marginaler og fremhæves
  cls <- paste("calc-table", if (identical(attr(df, "align"), "left")) "cells-left",
               if (isTRUE(attr(df, "margins"))) "with-margins")
  tags$div(class = "table-wrap", tags$table(class = cls, tags$thead(head), tags$tbody(rows)))
}

# title: overskriften på blokken, fx "Check in R (no simulation)" ved siden af simuleringskoden
code_tag <- function(code, open = FALSE, title = "R code") {
  if (is.null(code)) return(NULL)
  tags$details(class = "r-code", open = if (open) NA,
    tags$summary(title),
    tags$div(class = "code-box",
      tags$button(type = "button", class = "copy-code", "Copy"),
      # Uden mellemrum mellem <pre> og <code>, ellers bliver første linje rykket ind
      HTML(sprintf("<pre><code>%s</code></pre>", htmltools::htmlEscape(paste(tidy_code(code), collapse = "\n"))))
    )
  )
}

# R-koden med én sætning pr. linje, så den er let at skrive af (Kenan, 16.11.2026). Solverne må gerne skrive
# "a <- 1; b <- 2   # kommentar"; her bliver det til kommentaren på sin egen linje og én sætning pr. linje. En krop
# { a; b } på én linje skrives ud over flere linjer med indrykning. Semikolon i tekst og kommentarer røres ikke.
tidy_code <- function(code) {
  lines <- unlist(strsplit(as.character(code), "\n", fixed = TRUE))
  unlist(lapply(lines, function(ln) {
    ind <- sub("^(\\s*).*$", "\\1", ln)
    parts <- code_split(trimws(ln))
    out <- unlist(lapply(code_statements(parts$code), code_expand_braces, ind = ind))
    if (length(out) <= 1) return(ln)
    if (nzchar(parts$comment)) c(paste0(ind, parts$comment), out) else out
  }), use.names = FALSE)
}

# Del en linje i kode og kommentar (# uden for tekst)
code_split <- function(s) {
  ch <- strsplit(s, "")[[1]]
  q <- ""
  for (i in seq_along(ch)) {
    c1 <- ch[i]
    if (nzchar(q)) {
      if (c1 == q && (i == 1 || ch[i - 1] != "\\")) q <- ""
    } else if (c1 %in% c("\"", "'", "`")) {
      q <- c1
    } else if (c1 == "#") {
      return(list(code = trimws(substr(s, 1, i - 1)), comment = trimws(substr(s, i, nchar(s)))))
    }
  }
  list(code = trimws(s), comment = "")
}

# Positionerne af tegnet `what` uden for tekst og på dybde 0 (uden for parenteser og klammer)
code_top_positions <- function(s, what, open = c("(", "[", "{"), close = c(")", "]", "}")) {
  ch <- strsplit(s, "")[[1]]
  q <- ""
  depth <- 0
  pos <- integer()
  for (i in seq_along(ch)) {
    c1 <- ch[i]
    if (nzchar(q)) {
      if (c1 == q && (i == 1 || ch[i - 1] != "\\")) q <- ""
    } else if (c1 %in% c("\"", "'", "`")) {
      q <- c1
    } else if (c1 %in% open) {
      if (c1 == what && depth == 0) pos <- c(pos, i)
      depth <- depth + 1
    } else if (c1 %in% close) {
      depth <- depth - 1
      if (c1 == what && depth == 0) pos <- c(pos, i)
    } else if (c1 == what && depth == 0) {
      pos <- c(pos, i)
    }
  }
  pos
}

# Sætningerne i en linje: del ved semikolon på dybde 0
code_statements <- function(s) {
  if (!nzchar(s)) return(character())
  pos <- code_top_positions(s, ";")
  if (!length(pos)) return(s)
  starts <- c(1, pos + 1)
  ends <- c(pos - 1, nchar(s))
  out <- trimws(substring(s, starts, ends))
  out[nzchar(out)]
}

# En sætning med en krop { a; b } på én linje skrives ud over flere linjer
code_expand_braces <- function(s, ind = "") {
  pos <- code_top_positions(s, "{", open = c("(", "["), close = c(")", "]"))
  if (!length(pos)) return(paste0(ind, s))
  start <- pos[1]
  rest <- substr(s, start, nchar(s))
  close <- code_top_positions(rest, "}")
  close <- close[close > 1]
  if (!length(close)) return(paste0(ind, s))
  inner <- substr(rest, 2, close[1] - 1)
  stmts <- code_statements(trimws(inner))
  if (length(stmts) <= 1) return(paste0(ind, s))
  after <- trimws(substr(rest, close[1] + 1, nchar(rest)))
  c(paste0(ind, trimws(substr(s, 1, start - 1)), " {"),
    unlist(lapply(stmts, code_expand_braces, ind = paste0(ind, "  "))),
    paste0(ind, "}", if (nzchar(after)) paste0(" ", after)))
}

render_calc <- function(res) {
  if (inherits(res, "calc_error")) {
    return(tags$div(class = "result-error", tags$strong("Check input:"), res$message))
  }
  if (!is.null(res$sections)) return(tags$div(class = "result", sections_tag(res$sections, res$notes)))
  tags$div(class = "result",
    tags$div(class = "result-head",
      # Hovedsvaret (res$main, ellers det første) er størst og det eneste dobbeltunderstregede
      # res$main = 0: intet hovedsvar, alle svar vises ens i et gitter (fx To hændelser)
      if (identical(res$main, 0)) tags$div(class = "answers answers-grid", lapply(res$answers, answer_tag)) else {
        k <- if (!is.null(res$main) && res$main <= length(res$answers)) res$main else 1
        tags$div(class = "answers",
          if (length(res$answers)) answer_tag(res$answers[[k]], main = TRUE),
          if (length(res$answers) > 1) tags$div(class = "answers-rest", lapply(res$answers[-k], answer_tag)))
      }),
    # res$code_first: R-koden er en del af svaret (fx "angiv R-koden"), så den står åben under svarene
    if (isTRUE(res$code_first)) code_tag(res$code, open = TRUE),
    if (length(res$notes)) tags$div(class = "calc-notes", lapply(res$notes, note_tag)),
    tags$h3(class = "steps-title", "Steps"),
    steps_tag(res$steps)
  )
}

# Resultatet i afsnit (sections_result i R/utils_afsnit.R): spørgsmålenes svar, ét pr. linje med link til trinnene,
# svarene om emnet i øvrigt, og trinnene i ét sammenklappeligt afsnit pr. spørgsmål. Hvad der er åbent, styres videre
# af www/app.js (det sidst ændrede spørgsmål og det, brugeren selv har åbnet), ud fra data-key
section_link <- function(key, ..., class = NULL) tags$a(class = paste(c("sec-link", class), collapse = " "), href = "#", `data-key` = key, .noWS = "after", ...)
sections_tag <- function(s, notes = NULL) {
  few <- length(s$questions) <= 2
  error_tag <- function(x) tagList(if (x$error) tags$strong("Check input: "), x$message)
  nr_tag <- function(x) tags$span(class = "q-nr", sprintf("Q%d", x$nr))
  section <- function(x, last = FALSE) {
    # Resultatet står også i overskriften, undtagen en hel matrix
    short <- Filter(function(a) !grepl("matrix}", a$value, fixed = TRUE), x$answers)
    tags$details(class = "sec", `data-key` = x$key, open = if (few || last || x$error) NA,
      tags$summary(tags$span(class = "sec-title", if (!is.null(x$nr)) tagList(nr_tag(x), " · "), x$title),
        if (!is.null(x$nr)) lapply(short, function(a) tags$span(class = "sec-answer", sprintf("\\(%s\\)", answer_tex(a)))),
        if (x$error) tags$strong(class = "sec-answer", "Check input")),
      if (!is.null(x$message)) tags$p(class = if (x$error) "field-error" else "sec-message", error_tag(x)),
      if (length(x$steps)) steps_tag(x$steps))
  }
  n <- length(s$questions)
  tagList(
    tags$div(class = "result-head",
      if (n) tags$div(class = "q-answers", lapply(s$questions, function(x) section_link(x$key, class = "q-answer",
        nr_tag(x), tags$span(class = "q-answer-list", if (is.null(x$message)) lapply(x$answers, answer_tag) else tags$span(error_tag(x)))))),
      tags$details(class = "sec-about", `data-key` = "about-answers", open = if (!n) NA,
        tags$summary(s$about$title), tags$div(class = "answers answers-grid", lapply(s$about$answers, answer_tag)))),
    if (length(notes)) tags$div(class = "calc-notes", lapply(notes, note_tag)),
    tags$div(class = "sec-bar", tags$h3(class = "steps-title", "Steps"),
      tags$button(type = "button", class = "btn q-tool sec-all", `data-open` = "1", "Expand all"),
      tags$button(type = "button", class = "btn q-tool sec-all", `data-open` = "0", "Collapse all")),
    section(s$first), lapply(seq_len(n), function(i) section(s$questions[[i]], last = i == n)), section(s$about))
}

# En bemærkning er en tekst, eller list(summary, text) for en sammenklappelig forklaring (fx hvad (n k) betyder)
note_tag <- function(n) {
  if (!is.list(n)) return(tags$p(n))
  tags$details(class = "note-fold", tags$summary(n$summary), tags$p(n$text))
}

# Tabeller og R-kode vises under plottet
render_extra <- function(res) {
  if (inherits(res, "calc_error")) return(NULL)
  tags$div(class = "result-extra",
    if (!is.null(res$table) && !is.null(res$table_caption)) tags$p(class = "table-caption", res$table_caption),
    table_tag(res$table),
    lapply(res$extra, function(t) tagList(tags$h3(class = "steps-title", t$title), table_tag(t$df))),
    if (!isTRUE(res$code_first)) code_tag(res$code)
  )
}

# Kør en solver og fang fejl som en pæn besked
safe_solve <- function(expr) {
  tryCatch(expr, error = function(e) {
    structure(list(message = conditionMessage(e)), class = "calc_error")
  })
}

# Kobler et reaktivt resultat til output "res" og "plot" i et modul.
# view: valgfri reaktiv værdi, som gives videre til plots med argumentet view (fx drejning af
# 3D-grafen under Integraler), så plottet kan tegnes om, uden at resultatet regnes om
bind_result <- function(output, res, view = NULL) {
  output$res <- renderUI(render_calc(res()))
  output$extra <- renderUI(render_extra(res()))
  # Knappen "Draw plot" vises kun, når resultatet har et plot (fx ikke for MLE uden data)
  output$has_plot <- reactive({ r <- res(); !inherits(r, "calc_error") && is.function(r$plot) })
  outputOptions(output, "has_plot", suspendWhenHidden = FALSE)
  output$plot <- renderPlot({
    r <- res()
    req(!inherits(r, "calc_error"), is.function(r$plot))
    op <- par(mar = c(4, 4, 1, 1), family = "sans", col.axis = COL_MUTED, col.lab = COL_MARK, fg = COL_MUTED)
    on.exit(par(op))
    if (!is.null(view) && identical(names(formals(r$plot)), "view")) r$plot(view = view()) else r$plot()
  }, height = function() {
    # Et resultat kan selv vælge højden (res$plot_height), fx to plots side om side under Integraler
    r <- tryCatch(res(), error = function(e) NULL)
    h <- if (is.list(r)) r[["plot_height"]]
    if (is.null(h)) 300 else h
  }, res = 96)
  output$plot_caption <- renderUI({
    r <- res()
    if (inherits(r, "calc_error") || !length(r$plot_caption)) return(NULL)
    tags$div(class = "plot-caption", lapply(r$plot_caption, function(p) tags$p(HTML(p))))
  })
}

# Plottet tegnes først, når man trykker på knappen. Skjulte outputs beregnes ikke
# af Shiny, så det sparer også strøm.
# plot_open = TRUE: plottet er selve svaret (fx Tegn mængde), så det vises med det samme og
# står lige under svarene, uden knap
result_area <- function(ns, plot = TRUE, plot_open = FALSE) {
  if (plot_open) {
    return(tags$div(class = "paper",
      tags$div(class = "plot-block plot-open", plotOutput(ns("plot"), height = "auto"), uiOutput(ns("plot_caption"))),
      uiOutput(ns("res")),
      uiOutput(ns("extra"))))
  }
  tags$div(class = "paper",
    uiOutput(ns("res")),
    if (plot) conditionalPanel("output.has_plot", ns = ns, tags$div(class = "plot-block",
      actionButton(ns("show_plot"), "Draw plot", class = "btn-sm btn-outline-primary plot-toggle"),
      conditionalPanel("input.show_plot % 2 == 1", ns = ns,
        plotOutput(ns("plot"), height = "auto"),
        uiOutput(ns("plot_caption"))
      )
    )),
    uiOutput(ns("extra"))
  )
}

# Farver til plots: samme seks farver som app.css (se "Farver" i CLAUDE.md).
# Rød bruges ikke i plots: den er forbeholdt advarsler, og rød tæt på blå er svær for farveblinde.
# Markeringer er i stedet tykke og næsten-sorte, så de kan skelnes fra den blå kurve i gråtoner.
COL_INK <- "#1F3A8A"
COL_MARK <- "#1D2330"
COL_MUTED <- "#5B6576"
COL_GRID <- "#E4EBF3"
COL_FILL <- "#BFCBEA"

# Markerer en sandsynlighed på et CDF-plot som et lodret stykke fra y0 til y1 i punktet x,
# med stiplede aflæsningslinjer ind til y-aksen. Fx P(X > x) = 1 - F(x): x, F(x), 1.
# marks er en liste af list(x, y0, y1, col = valgfri farve).
draw_cdf_marks <- function(marks) {
  usr <- par("usr")
  for (m in marks) {
    if (is.null(m) || !all(is.finite(c(m$x, m$y0, m$y1)))) next
    if (m$x < usr[1] || m$x > usr[2]) next
    col <- if (is.null(m[["col"]])) COL_MARK else m[["col"]]
    for (y in c(m$y0, m$y1)) {
      if (y > 1e-9 && y < 1 - 1e-9) segments(usr[1], y, m$x, y, col = col, lty = 2)
    }
    segments(m$x, m$y0, m$x, m$y1, col = col, lwd = 4, lend = 1)
  }
}

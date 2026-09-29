# Kapitel 3 og 4: moduler --------------------------------------------------------

cond_js <- function(ns, id, values) {
  sprintf("[%s].includes(input['%s'])", paste0("'", values, "'", collapse = ","), ns(id))
}

# Diskrete standardfordelinger ------------------------------------------------------
mod_disc_ui <- function(id) {
  ns <- NS(id)
  choices <- setNames(names(DISC_DISTS), vapply(DISC_DISTS, `[[`, "", "label"))
  calc_page(ns,
    tagList(
      selectInput(ns("dist"), "Fordeling", choices, selected = "binomial"),
      uiOutput(ns("params")),
      selectInput(ns("query"), "Beregn", DISC_QUERIES, selected = "ge"),
      conditionalPanel(cond_js(ns, "query", c("eq", "le", "lt", "ge", "gt")), num_input(ns("x"), "x", "3")),
      conditionalPanel(cond_js(ns, "query", "between"),
        layout_columns(col_widths = c(6, 6), num_input(ns("a"), "a", "2"), num_input(ns("b"), "b", "4"))),
      input_hint
    ),
    note_ids = c("diskrete-fordelinger", "cdf", "r-diskret")
  )
}

mod_disc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$params <- renderUI(dist_param_inputs(session$ns, DISC_DISTS[[input$dist]]))
    res <- reactive({
      req(input$dist)
      safe_solve({
        spec <- DISC_DISTS[[input$dist]]
        P <- parse_params(spec, read_dist_params(input, spec))
        q <- input$query
        solve_disc(input$dist, P, q,
                   x = if (q != "between") parse_num(input$x, "x") else NA,
                   a = if (q == "between") parse_num(input$a, "a") else NA,
                   b = if (q == "between") parse_num(input$b, "b") else NA)
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

# Egen diskret fordeling ---------------------------------------------------------------
mod_custom_disc_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      radioButtons(ns("mode"), "Angiv fordelingen som", c("Liste af sandsynligheder" = "liste", "Formel i x" = "formel"),
                   selected = "formel"),
      textInput(ns("xs"), "Værdier af x", "1:4"),
      conditionalPanel(sprintf("input['%s'] == 'liste'", ns("mode")),
        textInput(ns("probs"), "P(X = x)", "0.1, 0.2, 0.3, 0.4")),
      conditionalPanel(sprintf("input['%s'] == 'formel'", ns("mode")),
        textInput(ns("p_expr"), "P(X = x) som udtryk (c findes automatisk)", "c*x")),
      textInput(ns("g"), "g(x) til E[g(X)] og fordelingen af g(X) (valgfrit)", "x^2"),
      textInput(ns("event"), "Hændelse i x (valgfrit)", "x >= 3"),
      tags$p(class = "input-hint", "Skriv * mellem tal og x (2*x). Hændelser skrives som betingelser: x >= 3, x == 1 | x == 4 eller x %% 2 == 0 (lige tal)."),
      input_hint
    ),
    note_ids = c("pmf", "middelvaerdi", "varians", "funktion-sv")
  )
}

mod_custom_disc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve({
        xs <- parse_vec(input$xs, "Værdier af x")
        if (input$mode == "liste") {
          solve_custom_disc(xs, "liste", probs = parse_vec(input$probs, "P(X = x)"),
                            g_expr = input$g, event_expr = input$event)
        } else {
          solve_custom_disc(xs, "formel", p_expr = input$p_expr, g_expr = input$g, event_expr = input$event)
        }
      })
    }) |> debounce(400)
    bind_result(output, res)
  })
}

# Kontinuerte standardfordelinger ---------------------------------------------------------
mod_cont_ui <- function(id) {
  ns <- NS(id)
  choices <- setNames(names(CONT_DISTS), vapply(CONT_DISTS, `[[`, "", "label"))
  calc_page(ns,
    tagList(
      selectInput(ns("dist"), "Fordeling", choices, selected = "normal"),
      uiOutput(ns("params")),
      selectInput(ns("query"), "Beregn", CONT_QUERIES),
      conditionalPanel(cond_js(ns, "query", c("le", "gt")), num_input(ns("x"), "x", "1.5")),
      conditionalPanel(cond_js(ns, "query", "between"),
        layout_columns(col_widths = c(6, 6), num_input(ns("a"), "a", "-1"), num_input(ns("b"), "b", "1"))),
      conditionalPanel(cond_js(ns, "query", "quantile"), num_input(ns("q"), "q (sandsynlighed)", "0.975")),
      conditionalPanel(cond_js(ns, "query", "cond"),
        layout_columns(col_widths = c(6, 6), num_input(ns("s"), "s", "1"), num_input(ns("t"), "t", "2"))),
      input_hint
    ),
    note_ids = c("uniform", "eksponential", "normal", "gamma", "r-kontinuert")
  )
}

mod_cont_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$params <- renderUI(dist_param_inputs(session$ns, CONT_DISTS[[input$dist]]))
    res <- reactive({
      req(input$dist)
      safe_solve({
        spec <- CONT_DISTS[[input$dist]]
        P <- parse_params(spec, read_dist_params(input, spec))
        q <- input$query
        solve_cont(input$dist, P, q,
                   x = if (q %in% c("le", "gt")) parse_num(input$x, "x") else NA,
                   a = if (q == "between") parse_num(input$a, "a") else NA,
                   b = if (q == "between") parse_num(input$b, "b") else NA,
                   q = if (q == "quantile") parse_num(input$q, "q") else NA,
                   s = if (q == "cond") parse_num(input$s, "s") else NA,
                   t = if (q == "cond") parse_num(input$t, "t") else NA)
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

# Egen tæthed -----------------------------------------------------------------------------
density_inputs <- function(ns, f = "c*x^2", lo = "0", hi = "1") {
  tagList(
    textInput(ns("f"), "Tæthed f(x) (c findes automatisk)", f),
    layout_columns(col_widths = c(6, 6),
      num_input(ns("lo"), "Fra", lo), num_input(ns("hi"), "Til", hi)),
    tags$p(class = "input-hint", "Uendelig: skriv Inf eller -Inf. Uden for intervallet er f(x) = 0.")
  )
}

mod_custom_cont_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      density_inputs(ns),
      num_input(ns("x0"), "F(x) i punktet x (valgfrit)", "0.5"),
      layout_columns(col_widths = c(6, 6),
        num_input(ns("a"), "P(a < X < b): a", "0.5"), num_input(ns("b"), "b", "1")),
      num_input(ns("q"), "Fraktil q (0.5 = median, valgfrit)", "0.5"),
      textInput(ns("g"), "g(x) til E[g(X)] (valgfrit)", ""),
      input_hint
    ),
    note_ids = c("pdf", "kont-middel")
  )
}

mod_custom_cont_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve({
        solve_custom_cont(input$f, parse_num(input$lo, "Fra"), parse_num(input$hi, "Til"),
                          x0 = opt_num(input$x0, "x"), a = opt_num(input$a, "a"), b = opt_num(input$b, "b"),
                          q = opt_num(input$q, "q"), g_expr = input$g)
      })
    }) |> debounce(500)
    bind_result(output, res)
  })
}

# Transformation Y = g(X) --------------------------------------------------------------------
mod_transform_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      density_inputs(ns, "1", "0", "1"),
      textInput(ns("g"), "Y = g(x)", "-log(x)"),
      textInput(ns("h"), "Invers x = h(y), hvis g er monoton (valgfrit)", "exp(-y)"),
      num_input(ns("y0"), "Beregn f_Y og F_Y i y (valgfrit)", "1"),
      tags$p(class = "input-hint", "Standardfordelinger skrives som tæthed, fx Exponential(2): 2*exp(-2*x) fra 0 til Inf."),
      input_hint
    ),
    note_ids = c("transformation", "kont-middel"),
    intro = "Med invers bruges transformationsformlen og h'(y) findes symbolsk. Uden invers bruges CDF-metoden numerisk."
  )
}

mod_transform_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve({
        solve_transform(input$f, parse_num(input$lo, "Fra"), parse_num(input$hi, "Til"),
                        input$g, input$h, y0 = opt_num(input$y0, "y"))
      })
    }) |> debounce(500)
    bind_result(output, res)
  })
}

# Noter ------------------------------------------------------------------------------------
mod_notes_ui <- function(id) {
  ns <- NS(id)
  chapters <- unique(vapply(NOTES, `[[`, "", "chapter"))
  secs_in <- function(ch) Filter(function(s) s$chapter == ch, NOTES)
  # Venstre: søgning og indholdsfortegnelse. Højre: ét kapitel ad gangen.
  # Skift af kapitel og søgefilter styres i www/app.js.
  tags$div(class = "notes-layout", id = ns("all"),
    tags$aside(class = "notes-toc",
      textInput(ns("q"), NULL, placeholder = "Søg, fx varians, bayes eller pnorm", width = "100%"),
      uiOutput(ns("hits_info")),
      tags$nav(
        lapply(seq_along(chapters), function(i) {
          tags$div(class = "toc-chapter", `data-chapter` = i,
            tags$button(type = "button", class = "toc-chapter-link", `data-chapter` = i, chapters[i]),
            tags$ul(class = "toc-sections",
              lapply(secs_in(chapters[i]), function(s)
                tags$li(tags$a(href = "#", class = "toc-section", `data-note` = s$id, s$title))))
          )
        })
      )
    ),
    tags$div(class = "notes-content",
      lapply(seq_along(chapters), function(i) {
        tags$div(class = "note-chapter-block", `data-chapter` = i,
          tags$h2(chapters[i]),
          lapply(secs_in(chapters[i]), note_section_tag))
      })
    )
  )
}

mod_notes_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    q <- reactive(input$q) |> debounce(250)
    observe({
      hits <- names(search_notes(q() %||% ""))
      session$sendCustomMessage("filter-notes", list(container = session$ns("all"), ids = as.list(hits),
                                                     all = !nzchar(trimws(q() %||% ""))))
      output$hits_info <- renderUI(
        if (nzchar(trimws(q() %||% ""))) tags$p(class = "input-hint",
          if (length(hits)) sprintf("%d afsnit matcher.", length(hits)) else "Ingen afsnit matcher. Prøv et kortere ord.")
      )
    })
  })
}

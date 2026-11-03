# Værktøjer → Lommeregner ------------------------------------------------------------------
mod_cas_ui <- function(id) {
  ns <- NS(id)
  when <- function(...) sprintf("[%s].indexOf(input['%s']) >= 0", paste0("'", c(...), "'", collapse = ","), ns("mode"))
  calc_page(ns,
    tagList(
      textInput(ns("expr"), "Udtryk eller ligning", "exp(2*log(x))*x^3"),
      radioButtons(ns("mode"), "Hvad skal der gøres?", CAS_MODES),
      uiOutput(ns("example")),
      actionButton(ns("next_ex"), "Vis et andet eksempel", class = "btn-sm btn-outline-primary fact-add"),
      conditionalPanel(when("simplify", "expand", "diff", "solve", "limit", "plot"),
        textInput(ns("var"), "Variabel", "", placeholder = "tom = x, eller den første")),
      conditionalPanel(when("diff"), num_input(ns("n"), "Antal gange", "1"), uiOutput(ns("n_hint"))),
      conditionalPanel(when("integrate"),
        layout_columns(col_widths = c(6, 6), num_input(ns("ia"), "x fra a =", "", placeholder = "tom"), num_input(ns("ib"), "til b =", "", placeholder = "tom"))),
      conditionalPanel(when("solve"),
        layout_columns(col_widths = c(6, 6), num_input(ns("qa"), "Søg fra", "-10"), num_input(ns("qb"), "til", "10"))),
      conditionalPanel(when("sum"),
        textInput(ns("idx"), "Indeks", "k"),
        layout_columns(col_widths = c(6, 6), num_input(ns("sa"), "fra", "1"), num_input(ns("sb"), "til", "Inf"))),
      conditionalPanel(when("limit"), num_input(ns("la"), "Går mod", "0")),
      conditionalPanel(when("plot"),
        layout_columns(col_widths = c(6, 6), num_input(ns("pa"), "Fra", "-5"), num_input(ns("pb"), "til", "5"))),
      input_hint
    ),
    note_ids = c("analyse", "stamfunktioner", "delvis-integration"),
    intro = "Virker som en lille, lokal udgave af Wolfram Alpha, helt uden internet: forenkl, gang ud, beregn, differentiér, integrér, løs ligninger, summer og grænseværdier. Svarene tjekkes numerisk, og trinnene kan skrives af."
  )
}

mod_cas_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Under "Antal gange": hvilken afledt tallet giver (1 → f′(x), 2 → f″(x) …)
    output$n_hint <- renderUI({
      n <- suppressWarnings(as.integer(trimws(input$n %||% "")))
      txt <- if (is.na(n) || n < 1) "Skriv et helt tal: 1 giver \\(f'(x)\\), 2 giver \\(f''(x)\\)." else
        sprintf("Giver %s den %s afledte.", sprintf("\\(%s\\),", deriv_label(n, "x")),
                c("første", "anden", "tredje", "fjerde", "femte", "sjette")[min(n, 6)])
      tags$p(class = "input-hint", HTML(txt))
    })

    # Eksempler: hver kategori har tre. Skift af kategori viser det første, knappen det næste
    ex_i <- reactiveVal(1)
    apply_example <- function(m, i) {
      ex <- CAS_EXAMPLE_SETS[[m]][[i]]
      updateTextInput(session, "expr", value = ex$expr)
      updateTextInput(session, "var", value = ex$var %||% "")
      if (!is.null(ex$n)) updateTextInput(session, "n", value = ex$n)
      ids <- switch(m, integrate = c("ia", "ib"), solve = c("qa", "qb"), sum = c("sa", "sb"),
                    limit = c("la", NA), plot = c("pa", "pb"), c(NA, NA))
      if (!is.na(ids[1])) updateTextInput(session, ids[1], value = ex$a %||% "")
      if (!is.na(ids[2])) updateTextInput(session, ids[2], value = ex$b %||% "")
      if (!is.null(ex$idx)) updateTextInput(session, "idx", value = ex$idx)
    }
    observeEvent(input$mode, {
      ex_i(1)
      apply_example(input$mode, 1)
    }, ignoreInit = TRUE)
    observeEvent(input$next_ex, {
      m <- input$mode
      i <- ex_i() %% length(CAS_EXAMPLE_SETS[[m]]) + 1
      ex_i(i)
      apply_example(m, i)
    })
    output$example <- renderUI({
      m <- input$mode %||% "simplify"
      i <- ex_i()
      tags$p(class = "input-hint", sprintf("Eksempel %d af %d: %s.", i, length(CAS_EXAMPLE_SETS[[m]]), CAS_EXAMPLE_ABOUT[[m]][i]))
    })
    res <- reactive({
      safe_solve({
        m <- input$mode
        switch(m,
          integrate = solve_cas(input$expr, m, a = input$ia, b = input$ib),
          solve = solve_cas(input$expr, m, var = input$var, a = input$qa, b = input$qb),
          sum = solve_cas(input$expr, m, idx = input$idx, a = input$sa, b = input$sb),
          limit = solve_cas(input$expr, m, var = input$var, a = input$la),
          plot = solve_cas(input$expr, m, var = input$var, a = input$pa, b = input$pb),
          diff = solve_cas(input$expr, m, var = input$var, n = input$n),
          solve_cas(input$expr, m, var = input$var))
      })
    }) |> debounce(500)
    bind_result(output, res)
  })
}

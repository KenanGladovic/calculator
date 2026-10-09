# Værktøjer → Regn og forenkl ------------------------------------------------------------------
mod_cas_ui <- function(id) {
  ns <- NS(id)
  when <- function(...) sprintf("[%s].indexOf(input['%s']) >= 0", paste0("'", c(...), "'", collapse = ","), ns("mode"))
  calc_page(ns,
    tagList(
      textInput(ns("expr"), "Udtryk eller ligning", "exp(2*log(x))*x^3"),
      radioButtons(ns("mode"), "Hvad skal der gøres?", CAS_MODES),
      uiOutput(ns("example")),
      conditionalPanel(when("simplify", "expand", "diff", "solve", "limit", "plot"),
        textInput(ns("var"), "Variabel", "", placeholder = "tom = x, eller den første")),
      conditionalPanel(when("diff"), num_input(ns("n"), "Antal gange", "1")),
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
    note_ids = c("stamfunktioner", "delvis-integration"),
    intro = "En lille, lokal lommeregner til udtryk: forenkl, gang ud, beregn, differentiér, integrér, løs ligninger, summer og grænseværdier. Svarene tjekkes numerisk, og trinnene kan skrives af."
  )
}

mod_cas_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$example <- renderUI(tags$p(class = "input-hint", CAS_EXAMPLES[[input$mode %||% "simplify"]]))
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

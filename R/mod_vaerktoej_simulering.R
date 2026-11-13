# Værktøjer → Simulering (Monte Carlo) ------------------------------------------------------------

# Simulering ---------------------------------------------------------------------------------
mod_sim_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Hvad skal simuleres?",
        radioButtons(ns("mode"), NULL, c("E[g(X)] for en fordeling" = "expect", "I to trin: Y givet X" = "two",
                                         "Et integral ∫ g(x) dx" = "integral")),
        conditionalPanel(sprintf("input['%s'] == 'expect'", ns("mode")),
          dist_picker_ui(ns("X"), "X følger", selected = "exponential"),
          textInput(ns("g"), "g(x)", "sin(x)")),
        conditionalPanel(sprintf("input['%s'] == 'two'", ns("mode")),
          dist_picker_ui(ns("X2"), "X følger", selected = "exponential"),
          selectInput(ns("ydist"), "Givet X = x følger Y", setNames(names(Y_GIVEN_X), vapply(Y_GIVEN_X, `[[`, "", "label")),
                      selected = "normal"),
          uiOutput(ns("yparams")),
          tags$p(class = "input-hint", "Skriv Y's parametre som udtryk i x, fx middelværdi x og varians 1.")),
        conditionalPanel(sprintf("input['%s'] == 'integral'", ns("mode")),
          textInput(ns("gi"), "g(x)", "x*sqrt(x + 2)"),
          layout_columns(col_widths = c(6, 6), num_input(ns("a"), "Fra a", "-2"), num_input(ns("b"), "Til b", "3")))
      ),
      input_section("Simulationen",
        layout_columns(col_widths = c(6, 6),
          num_input(ns("N"), "Antal N", "100000"), num_input(ns("seed"), "Seed", "1")),
        tags$p(class = "input-hint", "Brug det N, opgaven nævner. Samme seed giver samme tal.")
      ),
      input_hint
    ),
    note_ids = c("simulering", "middelvaerdi", "kont-middel"),
    intro = "Til opgaver af typen \"Bestem \\(E[g(X)]\\) ved simulering i R, og angiv R-koden\". Giver R-koden, estimatet med usikkerhed, en sætning om store tals lov og den eksakte værdi til sammenligning."
  )
}

mod_sim_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "2"), selected = "exponential")
    X2 <- dist_picker_server("X2", defaults = list(lambda = "3"), selected = "exponential")
    output$yparams <- renderUI({
      req(input$ydist)
      pars <- Y_GIVEN_X[[input$ydist]]$params
      do.call(layout_columns, c(list(col_widths = if (length(pars) == 1) 12 else c(6, 6)),
        lapply(names(pars), function(nm) textInput(session$ns(paste0("y_", nm)), pars[[nm]], SIM_Y_DEFAULTS[[input$ydist]][[nm]]))))
    })
    res <- reactive(safe_solve({
      N <- parse_int(input$N, "N", 10); seed <- parse_int(input$seed, "Seed")
      if (input$mode == "expect") {
        x <- X()
        solve_mc_expect(x$dist, x$P, input$g, N, seed)
      } else if (input$mode == "two") {
        req(input$ydist)
        x <- X2()
        pars <- names(Y_GIVEN_X[[input$ydist]]$params)
        ye <- lapply(setNames(pars, pars), function(nm) input[[paste0("y_", nm)]] %||% SIM_Y_DEFAULTS[[input$ydist]][[nm]])
        solve_mc_two_stage(x$dist, x$P, input$ydist, ye, N, seed)
      } else {
        solve_mc_integral(input$gi, parse_num(input$a, "a"), parse_num(input$b, "b"), N, seed)
      }
    })) |> debounce(600)
    bind_result(output, res)
  })
}

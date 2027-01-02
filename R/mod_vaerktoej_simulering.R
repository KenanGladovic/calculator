# Værktøjer → Simulering (Monte Carlo) ------------------------------------------------------------

# Simulering ---------------------------------------------------------------------------------
mod_sim_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("What should be simulated?",
        radioButtons(ns("mode"), NULL, c("E[g(X)] for a distribution" = "expect", "In two stages: Y given X" = "two",
                                         "An integral ∫ g(x) dx" = "integral", "R code: which integral?" = "code")),
        conditionalPanel(cond_js(ns, "mode", "expect"),
          dist_picker_ui(ns("X"), "X follows", selected = "exponential"),
          textInput(ns("g"), "g(x)", "sin(x)")),
        conditionalPanel(cond_js(ns, "mode", "two"),
          dist_picker_ui(ns("X2"), "X follows", selected = "exponential"),
          selectInput(ns("ydist"), "Given X = x, Y follows",
                      setNames(names(Y_GIVEN_X), vapply(Y_GIVEN_X, `[[`, "", "label")),
                      selected = "normal"),
          uiOutput(ns("yparams")),
          tags$p(class = "input-hint", "Write Y's parameters as expressions in x, e.g. mean x and variance 1.")),
        conditionalPanel(cond_js(ns, "mode", "integral"),
          textInput(ns("gi"), "g(x)", "x*sqrt(x + 2)"),
          layout_columns(col_widths = c(6, 6), num_input(ns("a"), "From a", "-2"), num_input(ns("b"), "To b", "3"))),
        conditionalPanel(cond_js(ns, "mode", "code"),
          textAreaInput(ns("code"), "The R code from the problem", "N = 1000000\nX = rexp(N,3)\nY = sin(X)/3\nmean(Y)",
                        rows = 7, resize = "vertical"),
          tags$p(class = "input-hint", "Paste the code as it stands. It is read, never run. N is read from the code."))
      ),
      conditionalPanel(cond_js(ns, "mode", "code", negate = TRUE), input_section("The simulation",
        layout_columns(col_widths = c(6, 6),
          num_input(ns("N"), "Number N", "1000000"), num_input(ns("seed"), "Seed", "1")),
        tags$p(class = "input-hint", "Use the N the problem mentions. The same seed gives the same numbers.")
      )),
      input_hint
    ),
    note_ids = c("simulering", "middelvaerdi", "kont-middel"),
    intro = "For problems of the type \"Find \\(E[g(X)]\\) by simulation in R, and give the R code\", and the reverse: \"Which integral does this R code approximate? Explain with the law of large numbers\" (R code: which integral?). Three things apart: the simulation with its R code, the exact value by hand step by step, and R code that checks the exact value without simulation (integrate() or a sum)."
  )
}

mod_sim_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "2"), selected = "exponential")
    X2 <- dist_picker_server("X2", defaults = list(lambda = "3"), selected = "exponential")
    output$yparams <- renderUI({
      req(input$ydist)
      y_given_x_inputs(session$ns, input$ydist)
    })
    res <- reactive(safe_solve({
      if (input$mode != "code") { N <- parse_int(input$N, "N", 10); seed <- parse_int(input$seed, "Seed") }
      if (input$mode == "code") {
        solve_mc_from_code(input$code %||% "")
      } else if (input$mode == "expect") {
        x <- X()
        solve_mc_expect(x$dist, x$P, input$g, N, seed)
      } else if (input$mode == "two") {
        req(input$ydist)
        x <- X2()
        solve_mc_two_stage(x$dist, x$P, input$ydist, read_y_given_x(input, input$ydist), N, seed)
      } else {
        solve_mc_integral(input$gi, parse_num(input$a, "a"), parse_num(input$b, "b"), N, seed)
      }
    })) |> debounce(600)
    bind_result(output, res)
  })
}

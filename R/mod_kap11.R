# Kapitel 11.2: diskret-tids Markovkæder

mod_markov_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The transition matrix",
        textAreaInput(ns("P"), "P: one row per state", "0 0.5 0.5\n0.1 0 0.9\n0.8 0.2 0", rows = 4,
                      resize = "vertical"),
        tags$p(class = "input-hint",
               "Numbers separated by spaces, fractions as 1/3. From a diagram: write one arrow per line, e.g. 1 -> 2: 0.4. With a parameter: write e.g. 1-p and p in the matrix and p = 0.5 under Parameter, then the formulas in p are also shown."),
        layout_columns(col_widths = c(6, 6),
          textInput(ns("states"), "States", "", placeholder = "empty: 1, 2, 3 …"),
          textInput(ns("consts"), "Parameter", "", placeholder = "e.g. p = 0.5")),
        textInput(ns("start"), "Start", "", placeholder = "e.g. X0 = 1 or 1/3, 1/3, 1/3 or X1: 1/2, 1/4, ?"),
        tags$p(class = "input-hint",
               "Start is either a state or the initial distribution with one probability per state. At another time: X1: 1/2, 1/4, ? (? is 1 minus the others).")),
      input_section("Questions",
        question_rows_ui(ns, MARKOV_QUESTIONS, defaults = list(list(type = "prob", a = "X2 = 2 | X0 = 1")),
          hint = "The answers to your questions come first. Classes, period, stationary distribution and limiting distribution are always under About the chain.",
          fold = TRUE)),
      input_hint),
    plot = FALSE,
    note_ids = c("mk-matrix", "saetning-e", "mk-nstep", "mk-klasser", "saetning-f", "mk-stationaer", "mk-graense-findes", "mk-absorption"),
    intro = "For problems on a Markov chain with transition matrix \\(P\\) or a state transition diagram: \\(P(X_2 = 3 \\mid X_0 = 1)\\), classes, period, stationary distribution, limiting distribution, mean return and hitting times and absorption. The systems of equations are set up before the solution."
  )
}

mod_markov_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, MARKOV_QUESTIONS, n_default = 1, fold = TRUE)
    res <- reactive(safe_solve({
      cs <- parse_consts(input$consts)
      m <- parse_markov(input$P, input$states, cs)
      solve_markov(m$P, m$states, parse_markov_start(input$start, m$states), qs(), fractions = m$fractions, arrows = m$arrows,
                   sym = markov_sym(m$cells, cs))
    })) |> debounce(400)
    bind_result(output, res)
    question_errors(output, qs, res)
  })
}

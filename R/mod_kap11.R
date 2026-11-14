# Kapitel 11.2: diskret-tids Markovkæder

mod_markov_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Overgangsmatricen",
        textAreaInput(ns("P"), "P: én række pr. tilstand", "0 0.5 0.5\n0.1 0 0.9\n0.8 0.2 0", rows = 4,
                      resize = "vertical"),
        tags$p(class = "input-hint",
               "Tal adskilt med mellemrum, brøker som 1/3. Fra et diagram: skriv én pil pr. linje, fx 1 -> 2: 0.4."),
        layout_columns(col_widths = c(6, 6),
          textInput(ns("states"), "Tilstande", "", placeholder = "tom: 1, 2, 3 …"),
          textInput(ns("consts"), "Parameter", "", placeholder = "fx p = 0.5")),
        textInput(ns("start"), "Start", "", placeholder = "fx X0 = 1 eller 1/3, 1/3, 1/3"),
        tags$p(class = "input-hint",
               "Start er enten en tilstand eller startfordelingen med én sandsynlighed pr. tilstand.")),
      input_section("Spørgsmål",
        question_rows_ui(ns, MARKOV_QUESTIONS, defaults = list(list(type = "prob", a = "X2 = 2 | X0 = 1")),
          hint = "Klasser, periode, stationær fordeling og grænsefordeling gives altid. Tilføj kun det, opgaven spørger om.")),
      input_hint),
    note_ids = c("mk-matrix", "mk-nstep", "mk-klasser", "mk-stationaer", "mk-absorption"),
    intro = "Til opgaver om en Markovkæde med overgangsmatrix \\(P\\) eller et overgangsdiagram: \\(P(X_2 = 3 \\mid X_0 = 1)\\), klasser, periode, stationær fordeling, grænsefordeling, middelventetider og absorption. Ligningssystemerne står opstillet før løsningen."
  )
}

mod_markov_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, MARKOV_QUESTIONS, n_default = 1)
    res <- reactive(safe_solve({
      m <- parse_markov(input$P, input$states, parse_consts(input$consts))
      solve_markov(m$P, m$states, parse_markov_start(input$start, m$states), qs())
    })) |> debounce(400)
    bind_result(output, res)
  })
}

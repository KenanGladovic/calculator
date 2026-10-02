# Kapitel 1 og 2: moduler -------------------------------------------------------

# To hændelser ------------------------------------------------------------------
mod_two_events_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      num_input(ns("pA"), "P(A)", "0.5"),
      num_input(ns("pB"), "P(B)", "0.4"),
      selectInput(ns("known"), "Hvad kender du ellers?", TWO_KNOWN, selected = "forening"),
      conditionalPanel(sprintf("!['uafh','disjunkt'].includes(input['%s'])", ns("known")),
                       num_input(ns("v"), two_known_label("forening"), "0.7")),
      input_hint
    ),
    note_ids = c("aksiomer", "inklusion", "betinget", "uafhaengighed"), plot = FALSE,
    intro = "Giv P(A), P(B) og én oplysning mere. Så findes resten: fællesmængde, forening, betingede sandsynligheder og om A og B er uafhængige."
  )
}

mod_two_events_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Feltnavnet viser, hvad tallet er, fx "P(A | B) ="
    observeEvent(input$known, {
      lab <- two_known_label(input$known)
      if (!is.null(lab)) updateTextInput(session, "v", label = lab)
    })
    res <- reactive({
      safe_solve({
        known <- input$known
        v <- if (known %in% c("uafh", "disjunkt")) NA else parse_prob(input$v, sub(" =$", "", two_known_label(known)))
        solve_two_events(parse_prob(input$pA, "P(A)"), parse_prob(input$pB, "P(B)"), known, v)
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

# Tre hændelser -------------------------------------------------------------------
mod_three_events_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      layout_columns(col_widths = c(4, 4, 4),
        num_input(ns("pA"), "P(A)", "0.5"), num_input(ns("pB"), "P(B)", "0.4"), num_input(ns("pC"), "P(C)", "0.3")),
      layout_columns(col_widths = c(4, 4, 4),
        num_input(ns("pAB"), "P(A∩B)", "0.2"), num_input(ns("pAC"), "P(A∩C)", "0.15"), num_input(ns("pBC"), "P(B∩C)", "0.1")),
      num_input(ns("pABC"), "P(A∩B∩C)", "0.05"),
      input_hint
    ),
    note_ids = c("inklusion", "uafhaengighed"), plot = FALSE,
    intro = "Inklusion–eksklusion for tre hændelser, plus sandsynligheden for ingen og for præcis én."
  )
}

mod_three_events_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve(solve_three_events(
        parse_prob(input$pA, "P(A)"), parse_prob(input$pB, "P(B)"), parse_prob(input$pC, "P(C)"),
        parse_prob(input$pAB, "P(A∩B)"), parse_prob(input$pAC, "P(A∩C)"), parse_prob(input$pBC, "P(B∩C)"),
        parse_prob(input$pABC, "P(A∩B∩C)")))
    }) |> debounce(300)
    bind_result(output, res)
  })
}

# Total sandsynlighed og Bayes --------------------------------------------------------
mod_bayes_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      textInput(ns("names"), "Navne på B₁, B₂, … (valgfrit)", "Syg, Rask"),
      textInput(ns("priors"), "P(Bᵢ) – skal summere til 1", "0.01, 0.99"),
      textInput(ns("liks"), "P(A | Bᵢ)", "0.95, 0.05"),
      input_hint
    ),
    note_ids = c("total", "bayes", "betinget"), plot = FALSE,
    intro = "B'erne skal dele udfaldsrummet op (klassedeling). A er den observerede hændelse, fx en positiv test."
  )
}

mod_bayes_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve({
        nm <- trimws(strsplit(input$names, "[,;]")[[1]])
        nm <- nm[nzchar(nm)]
        pri <- parse_vec(input$priors, "P(Bᵢ)")
        tex_names <- if (length(nm) == length(pri)) sprintf("\\text{%s}", nm) else NULL
        solve_bayes(pri, parse_vec(input$liks, "P(A | Bᵢ)"), tex_names)
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

# Kombinatorik ------------------------------------------------------------------------
mod_komb_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      radioButtons(ns("type"), "Type", KOMB_TYPES),
      conditionalPanel(sprintf("input['%s'] != 'multinomial'", ns("type")),
        num_input(ns("n"), "n (antal at vælge imellem)", "10"),
        num_input(ns("k"), "k (antal der vælges)", "3")),
      conditionalPanel(sprintf("input['%s'] == 'multinomial'", ns("type")),
        textInput(ns("counts"), "Antal af hver type, n₁, n₂, …", "1, 4, 4, 2"))
    ),
    note_ids = c("komb-oversigt", "binomial-koef", "multinomial", "komb-sandsynlighed"), plot = FALSE,
    intro = "Vælg ud fra to spørgsmål: betyder rækkefølgen noget, og må samme element vælges igen?"
  )
}

mod_komb_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve({
        if (input$type == "multinomial") {
          solve_komb("multinomial", counts = parse_vec(input$counts, "Antal"))
        } else {
          solve_komb(input$type, parse_int(input$n, "n", 0), parse_int(input$k, "k", 0))
        }
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

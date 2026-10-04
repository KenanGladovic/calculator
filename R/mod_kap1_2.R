# Kapitel 1 og 2: moduler -------------------------------------------------------

# To hændelser ------------------------------------------------------------------
mod_two_events_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      tags$div(class = "fact-head", "Det ved du"),
      tags$div(id = ns("facts"), class = "facts",
        lapply(seq_along(TWO_DEFAULT_FACTS), function(i) fact_row(ns, i, TWO_DEFAULT_FACTS[[i]]$type, TWO_DEFAULT_FACTS[[i]]$v))),
      actionButton(ns("add"), "+ Tilføj oplysning", class = "btn-sm btn-outline-primary fact-add"),
      tags$p(class = "input-hint", "Tre oplysninger er nok. Flere må gerne, hvis de passer sammen. Et tomt felt tæller ikke med."),
      input_hint
    ),
    note_ids = c("aksiomer", "inklusion", "betinget", "uafhaengighed"), plot = FALSE,
    intro = "Skriv det, opgaven giver om A og B, fx P(A), P(B) og P(A ∪ B), eller P(A), P(B | A) og P(B | Aᶜ). Så findes alle andre sandsynligheder, de fire felter og om A og B er uafhængige."
  )
}

TWO_DEFAULT_FACTS <- list(list(type = "pA", v = "0.5"), list(type = "pB", v = "0.4"), list(type = "forening", v = "0.7"))

# Én oplysning: [P(A ∪ B) ▾] = [0.7] [×]. Værdifeltet skjules ved "uafhængige" og "disjunkte"
fact_row <- function(ns, i, type = "a_givet_b", v = "") {
  sel <- ns(paste0("type", i))
  tags$div(id = ns(paste0("row", i)), class = "fact-row",
    tags$select(id = sel, class = "form-select fact-type", `aria-label` = sprintf("Oplysning %d", i),
      lapply(names(TWO_FACTS), function(nm) tags$option(value = TWO_FACTS[[nm]], selected = if (TWO_FACTS[[nm]] == type) NA, nm))),
    conditionalPanel(sprintf("!['uafh','disjunkt'].includes(input['%s'])", sel), class = "fact-value",
      tags$span(class = "fact-eq", "="),
      tags$input(id = ns(paste0("v", i)), type = "text", class = "form-control shiny-input-text", value = v,
                 `aria-label` = sprintf("Værdi for oplysning %d", i))),
    tags$button(id = ns(paste0("rm", i)), type = "button", class = "btn action-button fact-rm",
                `aria-label` = sprintf("Fjern oplysning %d", i), title = "Fjern", "×")
  )
}

mod_two_events_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rows <- reactiveVal(seq_along(TWO_DEFAULT_FACTS))
    watch_rm <- function(i) {
      force(i)
      observeEvent(input[[paste0("rm", i)]], {
        removeUI(paste0("#", ns(paste0("row", i))))
        rows(setdiff(rows(), i))
      }, ignoreInit = TRUE, once = TRUE)
    }
    for (i in seq_along(TWO_DEFAULT_FACTS)) watch_rm(i)
    n_made <- length(TWO_DEFAULT_FACTS)
    observeEvent(input$add, {
      n_made <<- n_made + 1
      insertUI(paste0("#", ns("facts")), "beforeEnd", fact_row(ns, n_made))
      rows(c(rows(), n_made))
      watch_rm(n_made)
    })

    res <- reactive({
      safe_solve({
        facts <- lapply(rows(), function(i) {
          type <- input[[paste0("type", i)]]
          req(type)
          txt <- input[[paste0("v", i)]]
          name <- names(TWO_FACTS)[TWO_FACTS == type]
          v <- if (type %in% c("uafh", "disjunkt") || is.null(txt) || !nzchar(trimws(txt))) NA else parse_prob(txt, sub(",.*$", "", name))
          list(type = type, v = v)
        })
        solve_two_facts(facts)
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
        num_input(ns("pAB"), "P(A ∩ B)", "0.2"), num_input(ns("pAC"), "P(A ∩ C)", "0.15"), num_input(ns("pBC"), "P(B ∩ C)", "0.1")),
      num_input(ns("pABC"), "P(A ∩ B ∩ C)", "0.05"),
      input_hint
    ),
    note_ids = c("inklusion", "uafhaengighed"), plot = FALSE,
    intro = "Giv P(A), P(B), P(C), de tre parvise snit og snittet af alle tre. Så findes P(mindst én) med inklusion–eksklusion, og sandsynlighederne for ingen, præcis én, præcis to og alle tre."
  )
}

mod_three_events_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve(solve_three_events(
        parse_prob(input$pA, "P(A)"), parse_prob(input$pB, "P(B)"), parse_prob(input$pC, "P(C)"),
        parse_prob(input$pAB, "P(A ∩ B)"), parse_prob(input$pAC, "P(A ∩ C)"), parse_prob(input$pBC, "P(B ∩ C)"),
        parse_prob(input$pABC, "P(A ∩ B ∩ C)")))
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
# Typen vælges med de to spørgsmål fra noterne (rækkefølge? tilbagelægning?), ikke fem knapper.
mod_komb_ui <- function(id) {
  ns <- NS(id)
  udvalg <- sprintf("input['%s'] == 'udvalg'", ns("what"))
  calc_page(ns,
    tagList(
      radioButtons(ns("what"), "Hvad tælles?", c(
        "Udvalg af k elementer blandt n" = "udvalg",
        "Ordninger, hvor nogle elementer er ens" = "multinomial")),
      conditionalPanel(udvalg,
        radioButtons(ns("orden"), "Betyder rækkefølgen noget?", c("Ja" = "ja", "Nej" = "nej"), inline = TRUE),
        radioButtons(ns("igen"), "Må samme element vælges igen?", c("Ja" = "ja", "Nej" = "nej"), inline = TRUE)),
      uiOutput(ns("about")),
      conditionalPanel(udvalg,
        num_input(ns("n"), "n (antal at vælge imellem)", "10"),
        num_input(ns("k"), "k (antal der vælges)", "3")),
      conditionalPanel(sprintf("input['%s'] == 'multinomial'", ns("what")),
        textInput(ns("counts"), "Antal af hver type, n₁, n₂, …", "1, 4, 4, 2")),
      input_section("Spørgsmål",
        question_rows_ui(ns, KOMB_QUESTIONS,
          hint = "Tilføj P(A), når opgaven spørger om en sandsynlighed. Skriv antal med choose(n,k), factorial(n) og ^, fx choose(4,2)*choose(48,3).")),
      input_hint
    ),
    note_ids = c("komb-oversigt", "binomial-koef", "multinomial", "komb-sandsynlighed"), plot = FALSE,
    intro = "Antal måder at vælge eller ordne elementer på, og sandsynlighed ved optælling, P(A) = |A| / |S|. Svar på de to spørgsmål til venstre, så vælges formlen."
  )
}

mod_komb_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    type <- reactive(if (input$what == "multinomial") "multinomial" else komb_type(input$orden, input$igen))
    output$about <- renderUI(tags$p(class = "input-hint dist-about", komb_about(type())))
    qs <- question_rows_server(input, session, KOMB_QUESTIONS)
    res <- reactive({
      safe_solve({
        if (type() == "multinomial") {
          solve_komb("multinomial", counts = parse_vec(input$counts, "Antal"), questions = qs())
        } else {
          solve_komb(type(), parse_int(input$n, "n", 0), parse_int(input$k, "k", 0), questions = qs())
        }
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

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
    intro = "Skriv det, opgaven giver om \\(A\\) og \\(B\\), fx \\(P(A)\\), \\(P(B)\\) og \\(P(A \\cup B)\\), eller \\(P(A)\\), \\(P(B \\mid A)\\) og \\(P(B \\mid A^c)\\). Så findes alle andre sandsynligheder, de fire felter og om \\(A\\) og \\(B\\) er uafhængige."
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
    note_ids = c("inklusion", "uafhaengighed", "saetning-a"), plot = FALSE,
    intro = "Giv \\(P(A)\\), \\(P(B)\\), \\(P(C)\\), de tre parvise snit og snittet af alle tre. Så findes \\(P(\\text{mindst én})\\) med inklusion–eksklusion, og sandsynlighederne for ingen, præcis én, præcis to og alle tre."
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
    intro = "\\(B_i\\)\'erne skal dele udfaldsrummet op (klassedeling). \\(A\\) er den observerede hændelse, fx en positiv test."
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

# Endeligt udfaldsrum ---------------------------------------------------------------------
mod_space_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Forsøget",
        textInput(ns("outcomes"), "Udfald i ét forsøg", "1:6"),
        num_input(ns("n"), "Antal forsøg (1–6)", "2"),
        textInput(ns("probs"), "Sandsynligheder for udfaldene (valgfrit)", "", placeholder = "tom = lige sandsynlige"),
        tags$p(class = "input-hint", "Terning: 1:6. Mønt: 0, 1 (0 = plat, 1 = krone). Skævt: skriv sandsynlighederne i samme rækkefølge.")
      ),
      input_section("Hændelser",
        textInput(ns("A"), "A", "x1 %% 2 == 0"),
        textInput(ns("B"), "B (valgfri)", "s >= 10"),
        textInput(ns("C"), "C: betinget uafhængighed givet C (valgfri)", "", placeholder = "fx x1 == x2"),
        tags$p(class = "input-hint", HTML("Brug <b>x1, x2, …</b> for hvert forsøg og <b>s</b> for summen. Eksempler: x1 %% 2 == 0 (første er lige), s >= 10 (summen), x1 == x2 (ens øjne), pmax(x1, x2) == 6 (største er 6)."))
      )
    ),
    note_ids = c("modeller", "betinget", "uafhaengighed", "betinget-uafh"), plot = FALSE,
    intro = "Til opgaver med terninger, mønter og lignende. Udfaldsrummet laves automatisk, og hændelser skrives som betingelser. Svarene gives som brøker \\(|A|/|\\Omega|\\)."
  )
}

mod_space_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      pr <- if (nzchar(trimws(input$probs))) parse_vec(input$probs, "Sandsynligheder") else NULL
      solve_sample_space(parse_vec(input$outcomes, "Udfald"), parse_int(input$n, "Antal forsøg", 1), pr,
                         input$A, input$B, input$C)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Total sandsynlighed og Bayes med fordelinger ------------------------------------------------
# Bogens ord: klassedeling B_1, …, B_k, fordelingen af X givet B_i, observeret hændelse A.
MIX_DEFAULTS <- list(
  list(name = "Krone", w = "1/2", dist = "uniform", P = list(a = "0", b = "5")),
  list(name = "Plat", w = "1/2", dist = "uniform", P = list(a = "0", b = "10")),
  list(name = "Tredje", w = "0", dist = "uniform", P = list(a = "0", b = "1")),
  list(name = "Fjerde", w = "0", dist = "uniform", P = list(a = "0", b = "1"))
)

mod_mix_ui <- function(id) {
  ns <- NS(id)
  comp <- function(i) {
    d <- MIX_DEFAULTS[[i]]
    tags$div(class = "mix-comp",
      tags$div(class = "mix-comp-head", sprintf("Hændelse B%s", c("₁", "₂", "₃", "₄")[i])),
      layout_columns(col_widths = c(7, 5),
        textInput(ns(paste0("name", i)), "Navn", d$name),
        num_input(ns(paste0("w", i)), sprintf("P(B%s)", c("₁", "₂", "₃", "₄")[i]), d$w)),
      dist_picker_ui(ns(paste0("d", i)), sprintf("Fordeling af X givet B%s", c("₁", "₂", "₃", "₄")[i]), selected = d$dist))
  }
  calc_page(ns,
    tagList(
      input_section("Klassedeling B₁, B₂, …",
        radioButtons(ns("k"), "Antal hændelser", c("2" = 2, "3" = 3, "4" = 4), inline = TRUE),
        comp(1), comp(2),
        conditionalPanel(sprintf("input['%s'] >= 3", ns("k")), comp(3)),
        conditionalPanel(sprintf("input['%s'] >= 4", ns("k")), comp(4))
      ),
      input_section("Observeret hændelse A: X ligger mellem",
        layout_columns(col_widths = c(6, 6), num_input(ns("a"), "fra", "4"), num_input(ns("b"), "til", "7")),
        tags$p(class = "input-hint", "A = {fra ≤ X ≤ til}, fx at målingen blev mellem 4 og 7. Det er ikke fordelingens parametre. Én bestemt værdi (diskret X): skriv samme tal i begge. Ingen grænse: Inf eller -Inf.")
      ),
      input_hint
    ),
    note_ids = c("total", "bayes"), plot = FALSE,
    intro = "Eksempel: kast en mønt. Krone giver \\(X \\sim \\text{Uniform}(0, 5)\\), plat giver \\(X \\sim \\text{Uniform}(0, 10)\\). Du ser, at \\(X\\) blev mellem 4 og 7. Hvad er \\(P(\\text{krone} \\mid 4 \\le X \\le 7)\\)? Siden finder \\(P(A \\mid B_i)\\) fra hver fordeling, \\(P(A)\\) med loven om total sandsynlighed og P(Bᵢ | A) med Bayes."
  )
}

mod_mix_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    picks <- lapply(1:4, function(i) {
      d <- MIX_DEFAULTS[[i]]
      dist_picker_server(paste0("d", i), defaults = d$P, selected = d$dist)
    })
    res <- reactive(safe_solve({
      req(input$k)
      k <- as.integer(input$k)
      comps <- lapply(seq_len(k), function(i) picks[[i]]())
      solve_mixture(vapply(seq_len(k), function(i) { nm <- trimws(input[[paste0("name", i)]]); if (nzchar(nm)) nm else paste0("B", i) }, ""),
                    vapply(seq_len(k), function(i) parse_prob(input[[paste0("w", i)]], sprintf("Sandsynlighed %d", i)), 0),
                    vapply(comps, `[[`, "", "dist"), lapply(comps, `[[`, "P"),
                    parse_num(input$a, "a"), parse_num(input$b, "b"))
    })) |> debounce(400)
    bind_result(output, res)
  })
}

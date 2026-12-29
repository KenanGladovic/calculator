# Kapitel 1 og 2: moduler -------------------------------------------------------

# To hændelser ------------------------------------------------------------------
mod_two_events_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      tags$div(class = "fact-head", "What you know"),
      tags$div(id = ns("facts"), class = "facts",
        lapply(seq_along(TWO_DEFAULT_FACTS),
               function(i) fact_row(ns, i, TWO_DEFAULT_FACTS[[i]]$type, TWO_DEFAULT_FACTS[[i]]$v))),
      actionButton(ns("add"), "+ Add fact", class = "btn-sm btn-outline-primary fact-add"),
      tags$p(class = "input-hint",
             "Three facts are enough. More are fine if they agree. An empty field does not count."),
      input_hint
    ),
    note_ids = c("aksiomer", "inklusion", "betinget", "uafhaengighed"), plot = FALSE,
    intro = "Enter what the problem gives about \\(A\\) and \\(B\\), e.g. \\(P(A)\\), \\(P(B)\\) and \\(P(A \\cup B)\\), or \\(P(A)\\), \\(P(B \\mid A)\\) and \\(P(B \\mid A^c)\\). Then all other probabilities are found, the four cells, and whether \\(A\\) and \\(B\\) are independent."
  )
}

TWO_DEFAULT_FACTS <- list(list(type = "pA", v = "0.5"), list(type = "pB", v = "0.4"),
                          list(type = "forening", v = "0.7"))

# Én oplysning: [P(A ∪ B) ▾] = [0.7] [×]. Værdifeltet skjules ved "uafhængige" og "disjunkte"
fact_row <- function(ns, i, type = "a_givet_b", v = "") {
  tags$div(id = ns(paste0("row", i)), class = "fact-row",
    tags$select(id = ns(paste0("type", i)), class = "form-select fact-type", `aria-label` = sprintf("Oplysning %d", i),
      lapply(names(TWO_FACTS),
             function(nm) tags$option(value = TWO_FACTS[[nm]], selected = if (TWO_FACTS[[nm]] == type) NA, nm))),
    conditionalPanel(cond_js(ns, paste0("type", i), c("uafh", "disjunkt"), negate = TRUE), class = "fact-value",
      tags$span(class = "fact-eq", "="),
      tags$input(id = ns(paste0("v", i)), type = "text", class = "form-control shiny-input-text", value = v,
                 `aria-label` = sprintf("Value of fact %d", i))),
    tags$button(id = ns(paste0("rm", i)), type = "button", class = "btn action-button fact-rm",
                `aria-label` = sprintf("Remove fact %d", i), title = "Remove", "×")
  )
}

mod_two_events_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    rows <- dynamic_rows(input, session, "facts", "add", "row", "rm",
                         function(i) fact_row(session$ns, i), length(TWO_DEFAULT_FACTS))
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
        num_input(ns("pAB"), "P(A ∩ B)", "0.2"), num_input(ns("pAC"), "P(A ∩ C)", "0.15"),
        num_input(ns("pBC"), "P(B ∩ C)", "0.1")),
      num_input(ns("pABC"), "P(A ∩ B ∩ C)", "0.05"),
      input_hint
    ),
    note_ids = c("inklusion", "uafhaengighed", "saetning-a"), plot = FALSE,
    intro = "Give \\(P(A)\\), \\(P(B)\\), \\(P(C)\\), the three pairwise intersections and the intersection of all three. Then \\(P(\\text{at least one})\\) is found by inclusion-exclusion, and the probabilities of none, exactly one, exactly two and all three."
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
      textInput(ns("names"), "Names of B₁, B₂, … (optional)", "Ill, Healthy"),
      textInput(ns("priors"), "P(Bᵢ) – must sum to 1", "0.01, 0.99"),
      textInput(ns("liks"), "P(A | Bᵢ)", "0.95, 0.05"),
      input_hint
    ),
    note_ids = c("total", "bayes", "betinget"), plot = FALSE,
    intro = "The \\(B_i\\) must divide the sample space (a partition). \\(A\\) is the observed event, e.g. a positive test."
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
      conditionalPanel(cond_js(ns, "type", "multinomial", negate = TRUE),
        num_input(ns("n"), "n (number to choose from)", "10"),
        num_input(ns("k"), "k (number chosen)", "3")),
      conditionalPanel(cond_js(ns, "type", "multinomial"),
        textInput(ns("counts"), "Number of each type, n₁, n₂, …", "1, 4, 4, 2"))
    ),
    note_ids = c("komb-oversigt", "binomial-koef", "multinomial", "komb-sandsynlighed"), plot = FALSE,
    intro = "Choose from two questions: does the order matter, and may the same element be chosen again?"
  )
}

mod_komb_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve({
        if (input$type == "multinomial") {
          solve_komb("multinomial", counts = parse_vec(input$counts, "Count"))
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
      input_section("The experiment",
        textInput(ns("outcomes"), "Outcomes in one trial", "1:6"),
        num_input(ns("n"), "Number of trials (1–6)", "2"),
        textInput(ns("probs"), "Probabilities of the outcomes (optional)", "", placeholder = "empty = equally likely"),
        tags$p(class = "input-hint",
               "Die: 1:6. Coin: 0, 1 (0 = tails, 1 = heads). Biased: write the probabilities in the same order.")
      ),
      input_section("Events",
        textInput(ns("A"), "A", "x1 %% 2 == 0"),
        textInput(ns("B"), "B (optional)", "s >= 10"),
        textInput(ns("C"), "C: conditional independence given C (optional)", "", placeholder = "e.g. x1 == x2"),
        tags$p(class = "input-hint",
               HTML("Use <b>x1, x2, …</b> for each trial and <b>s</b> for the sum. Examples: x1 %% 2 == 0 (the first is even), s >= 10 (the sum), x1 == x2 (equal faces), pmax(x1, x2) == 6 (the largest is 6)."))
      )
    ),
    note_ids = c("modeller", "betinget", "uafhaengighed", "betinget-uafh"), plot = FALSE,
    intro = "For problems with dice, coins and the like. The sample space is built automatically, and events are written as conditions. The answers are given as fractions \\(|A|/|\\Omega|\\)."
  )
}

mod_space_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      pr <- if (nzchar(trimws(input$probs))) parse_vec(input$probs, "Probabilities") else NULL
      solve_sample_space(parse_vec(input$outcomes, "Outcomes"), parse_int(input$n, "Number of trials", 1), pr,
                         input$A, input$B, input$C)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Total sandsynlighed og Bayes med fordelinger ------------------------------------------------
# Bogens ord: klassedeling B_1, …, B_k, fordelingen af X givet B_i, observeret hændelse A.
MIX_DEFAULTS <- list(
  list(name = "Heads", w = "1/2", dist = "uniform", P = list(a = "0", b = "5")),
  list(name = "Tails", w = "1/2", dist = "uniform", P = list(a = "0", b = "10")),
  list(name = "Third", w = "0", dist = "uniform", P = list(a = "0", b = "1")),
  list(name = "Fourth", w = "0", dist = "uniform", P = list(a = "0", b = "1"))
)

mod_mix_ui <- function(id) {
  ns <- NS(id)
  comp <- function(i) {
    d <- MIX_DEFAULTS[[i]]
    tags$div(class = "mix-comp",
      tags$div(class = "mix-comp-head", sprintf("Event B%s", c("₁", "₂", "₃", "₄")[i])),
      layout_columns(col_widths = c(7, 5),
        textInput(ns(paste0("name", i)), "Name", d$name),
        num_input(ns(paste0("w", i)), sprintf("P(B%s)", c("₁", "₂", "₃", "₄")[i]), d$w)),
      dist_picker_ui(ns(paste0("d", i)), sprintf("Distribution of X given B%s", c("₁", "₂", "₃", "₄")[i]),
                     selected = d$dist))
  }
  calc_page(ns,
    tagList(
      input_section("Partition B₁, B₂, …",
        radioButtons(ns("k"), "Number of events", c("2" = 2, "3" = 3, "4" = 4), inline = TRUE),
        comp(1), comp(2),
        conditionalPanel(sprintf("input['%s'] >= 3", ns("k")), comp(3)),
        conditionalPanel(sprintf("input['%s'] >= 4", ns("k")), comp(4))
      ),
      input_section("Observed event A: X lies between",
        layout_columns(col_widths = c(6, 6), num_input(ns("a"), "from", "4"), num_input(ns("b"), "to", "7")),
        tags$p(class = "input-hint",
               "A = {from ≤ X ≤ to}, e.g. that the measurement was between 4 and 7. These are not the parameters of the distribution. One specific value (discrete X): write the same number in both. No limit: Inf or -Inf.")
      ),
      input_hint
    ),
    note_ids = c("total", "bayes"),
    intro = "Example: toss a coin. Heads gives \\(X \\sim \\text{Uniform}(0, 5)\\), tails gives \\(X \\sim \\text{Uniform}(0, 10)\\). You see that \\(X\\) was between 4 and 7. What is \\(P(\\text{heads} \\mid 4 \\le X \\le 7)\\)? The page finds \\(P(A \\mid B_i)\\) from each distribution, \\(P(A)\\) with the law of total probability and \\(P(B_i \\mid A)\\) with Bayes' rule. It also gives the PDF \\(f_X(x)\\) and the CDF \\(F_X(x)\\) of \\(X\\) piece by piece (the PMF if all the distributions are discrete)."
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
                    vapply(seq_len(k),
                           function(i) parse_prob(input[[paste0("w", i)]], sprintf("Probability %d", i)), 0),
                    vapply(comps, `[[`, "", "dist"), lapply(comps, `[[`, "P"),
                    parse_num(input$a, "a"), parse_num(input$b, "b"))
    })) |> debounce(400)
    bind_result(output, res)
  })
}

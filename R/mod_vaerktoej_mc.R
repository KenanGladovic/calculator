# Værktøjer → Multiple choice-tjek (se docs/PLAN_multiple_choice.md og R/solvers_vaerktoej_mc.R) ----------------

MC_EXAMPLE_SCEN <- "X ~ N(2, 9)
Y ~ N(0, 1)
Z ~ N(0, 1)
independent: X, Y, Z"
MC_EXAMPLE_CLAIMS <- paste(
  "1: E(X^2) == 4", "2: P(Z <= -1.96) == 1 - P(Z >= 1.96)", "3: quantile(Z, 0.5) == 0", "4: X/3 + Y ~ N(2/3, 4)",
  "5: X - Y ~ N(2, 8)", "6: X^2 ~ chisq(1)", "7: ((X - 2)/3)^2 + Y^2 ~ chisq(2)", "8: cor(X, Z) > 0",
  "9: Cov(Y + Z, Y - Z) == 0", "10: cor(X + Y, X + Z) == 1", sep = "
")

# Skabelonerne til knappen "Insert template". De sættes ind nederst i feltet, og intet slettes.
# claims: forslag til påstande, som sættes ind nederst i påstandsfeltet (heller intet slettet her)
MC_TEMPLATES <- list(
  cdf = list(label = "CDF", text = "{A} cdf:
  0, x <= 0
  x^3/8, 0 < x < 2
  1, x >= 2"),
  pdf = list(label = "PDF", text = "{A} pdf:
  3*x^2, 0 < x < 1
  0, otherwise"),
  pmf = list(label = "PMF", text = "{A} ~ pmf(c(0, 1, 2), c(0.25, 0.5, 0.25))"),
  table = list(label = "Joint table", text = "({A}, {B}) table:
      0     1     2
0     0.1   0.2   0.1
1     0.2   0.3   0.1"),
  piecewise = list(label = "Derived variable (piecewise)", text = "{A} = {
  1, X <= 1
  0, X > 1
}"),
  events = list(label = "Events", text = "events: A, B, C
P(A) = 0.6
P(B) = 0.2
P(A and B) = 0.05
P(C) = 0.25"),
  markov = list(label = "Markov chain (matrix)", text = "markov:
0.5 0.5 0
0 0.5 0.5
1 0 0
start: X0 = 1"),
  markov_arrows = list(label = "Markov chain (arrows)", text = "markov:
1 -> 2: 0.5
1 -> 1: 0.5
2 -> 3: 1
3 -> 1: 1"),
  markov_any = list(label = "Any Markov chain", text = "markov: any finite chain",
    claims = "if irreducible then all_recurrent
if has_selfloop then aperiodic
if i -> j then steps(i, j) < r"))

# {A} og {B} i en skabelon bliver til navne, der ikke er brugt i scenariet endnu (X, Y, Z, W …),
# så en ny blok ikke giver "defined twice". P, E og R er udeladt, fordi de er funktioner i påstandene
mc_fill_template <- function(t, cur) {
  used <- unique(unlist(regmatches(cur, gregexpr("[A-Za-z]\\w*", cur))))
  free <- setdiff(c("X", "Y", "Z", "W", "V", "U", "S", "T", "A", "B", "C", "D", "G", "H", "K", "L", "M"), used)
  t <- sub("{A}", free[1], t, fixed = TRUE)
  sub("{B}", free[2], t, fixed = TRUE)
}

# Knappen "Insert template" som en Bootstrap-dropdown (lokal, ingen CDN). Et valg sender input$tmpl
mc_template_menu <- function(ns) {
  tags$div(class = "dropdown mc-template",
    tags$button(type = "button", class = "btn btn-sm btn-outline-primary dropdown-toggle", `data-bs-toggle` = "dropdown",
                `aria-expanded` = "false", "Insert template"),
    tags$ul(class = "dropdown-menu", lapply(names(MC_TEMPLATES), function(k) tags$li(tags$a(
      class = "dropdown-item", href = "#", MC_TEMPLATES[[k]]$label,
      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", ns("tmpl"), k))))))
}

# Hjælpen: grupper med overskrift, én forklaring over hvert eksempel og en knap "Insert", der sætter eksemplet
# ind nederst i feltet (www/app.js, .mc-insert). Eksemplerne testes i test-mc-visning.R, så de altid kan læses
MC_HELP_SCEN <- list(
  list(title = "Distributions", hint = "[IPSR]'s parameters. Also Bernoulli, Binomial, Pascal, Uniform, Gamma, chisq and t.",
       items = list(c("Normal N(μ, σ²) with the variance", "X ~ N(2, 9)"),
                    c("Poisson(λ)", "Y ~ Poisson(1)"),
                    c("Geometric(p) counts trials, so it starts at 1", "W ~ Geometric(1/2)"),
                    c("Exponential(λ) with rate λ, so the mean is 1/λ", "T ~ Exponential(3)"))),
  list(title = "Own PMF, PDF or CDF",
       items = list(c("own PMF: the values, then the probabilities", "X ~ pmf(c(-1, 0, 1), c(0.2, 0.3, 0.5))"),
                    c("own PDF on (a, b)", "X ~ pdf(3*x^2, 0, 1)"),
                    c("own CDF on (a, b)", "X ~ cdf(x^3/8, 0, 2)"),
                    c("in pieces: 'formula, condition' on each line (otherwise = the rest)", "X cdf:\n  0, x <= 0\n  x^3/8, 0 < x < 2\n  1, x >= 2"),
                    c("a PDF in pieces", "X pdf:\n  3*x^2, 0 < x < 1\n  0, otherwise"))),
  list(title = "Joint table",
       items = list(c("first line the y values, then each x value with its row of probabilities",
                      "(X, Y) table:\n      -1    0    2\n0     0.5   0    0.14\n1     0.04  0.2  0.08\n2     0.03  0.01 0"),
                    c("in one line, row by row", "(X, Y) ~ table(x = c(0, 1), y = c(0, 1), p = c(0.1, 0.2, 0.3, 0.4))"))),
  list(title = "Derived variables", hint = "|Y| may be written as abs(Y) or |Y| in a definition.",
       items = list(c("a function of the variables", "Z = X * abs(Y)"),
                    c("in pieces, ending with }", "U = {\n  1, X <= 1\n  0, X > 1\n}"))),
  list(title = "Independence", hint = "Must be written. Without it, statements about both X and Y cannot be checked.",
       items = list(c("independent variables", "independent: X, Y, Z"))),
  list(title = "Parameters", hint = "Greek letters are allowed. Several values are tried, which is not a proof.",
       items = list(c("positive", "parameter s > 0"), c("a probability", "parameter p in (0, 1)"),
                    c("any real number", "parameter mu in R"), c("a whole number", "parameter n integer >= 1"),
                    c("n → ∞", "parameter n large"))),
  list(title = "Events", hint = "Instead of variables, at most 4 events. Only what the problem gives.",
       items = list(c("the events and what is known", "events: A, B, C\nP(A) = 0.6\nP(A and B) = 0.05"),
                    c("disjoint events", "disjoint(A, B)"), c("a subset", "A subset B"),
                    c("independent events", "independent: A, B"), c("no outcome has probability 0", "all outcomes positive"))),
  list(title = "Markov chains", hint = "Only the chain in the scenario. Each row of P must sum to 1. Start and states are optional.",
       items = list(c("a given chain: the matrix P, one row per state", "markov:\n0.5 0.5\n1 0"),
                    c("or as arrows from the diagram", "markov:\n1 -> 2: 0.4\n1 -> 1: 0.6\n2 -> 1: 1"),
                    c("the start state", "start: X0 = 2"), c("a start distribution", "start: X0: 1/2, 1/2"),
                    c("other names for the states", "states: 0, 1"),
                    c("any finite chain: the tool looks for counterexamples", "markov: any finite chain"),
                    c("an assumption for all chains (one per line after markov:)", "irreducible"),
                    c("at most 2 states", "r <= 2"))))

MC_HELP_CLAIMS <- list(
  list(title = "Comparison of numbers", hint = "Write ==, !=, <, <=, > or >=. A single = also works. Write E(X) (E[X] also works).",
       items = list(c("mean", "E(X^2) == 1"), c("variance", "Var(2*X - Y) == 3"), c("standard deviation", "sd(X) == 3"))),
  list(title = "Probabilities", hint = "Inside P() and E(), | means \"given\". Write \"or\" and \"and\" as words. A double inequality 1 <= X <= 2 cannot be read.",
       items = list(c("probability", "P(X > 0) == 0.5"), c("given", "P(X == 1 | Y == 0) == 0.2"),
                    c("or", "P(X == 2 or Y == -1) < 0.5"), c("between 1 and 2", "P(1 <= X and X <= 2) > 0.5"),
                    c("mean given an event", "E(X | Y == 0) == 1"))),
  list(title = "Correlation", hint = "The sign of the correlation is the sign of Cov. Use cor only when the statement names a number.",
       items = list(c("negatively correlated", "Cov(X, Y) < 0"), c("positively correlated", "Cov(X, Y) > 0"),
                    c("uncorrelated", "Cov(X, Y) == 0"), c("the correlation is 1", "cor(X, Z) == 1"))),
  list(title = "Distribution and range",
       items = list(c("distribution", "X - Y ~ N(2, 8)"), c("same distribution (not X = Y)", "same(X, Y/2)"),
                    c("continuous or discrete", "continuous(X^2 + Y^2)"), c("range, finite", "R(Z) == {0, 1, 2, 4}"),
                    c("range, infinite", "R(X) == {1, 2, 3, ...}"),
                    c("range, an interval", "R(X) == (0, Inf)"), c("quantile and median", "quantile(Z, 0.9) == 1.28"))),
  list(title = "Independence",
       items = list(c("independent variables", "independent(X, Y)"))),
  list(title = "Large n and estimators",
       hint = "\"… is an estimate\" cannot be checked: an estimate must not contain the unknown parameter, so θ²·V/6 is not one. Conceptual statements (e.g. about the p-value) cannot be written as claims: see the note \"Multiple choice: typical traps\".",
       items = list(c("mean of n copies (with parameter n large)", "P(mean_n(Y, n) > 2) > 0.9"),
                    c("unbiased estimate of 1/θ (with parameter theta)", "E(V/6) == 1/theta"))),
  list(title = "Events", hint = "Only with events: A, B, C in the scenario. A statement is true if it necessarily holds.",
       items = list(c("union, intersection, difference", "P(A or B) <= 0.75"), c("not empty", "A != empty"),
                    c("not a subset", "not (C subset B)"), c("if … then", "if P(C - A) == 0 then C subset A"))),
  list(title = "Markov chains",
       hint = "Only with markov: in the scenario. With any finite chain, i and j mean all states. Danish words (irreducibel, rekurrent …) also work.",
       items = list(c("the whole chain", "irreducible"), c("aperiodic: every state has period 1", "aperiodic"),
                    c("number of classes", "classes == 2"), c("a limiting distribution exists", "has_limiting"),
                    c("exactly one stationary distribution", "unique_stationary"),
                    c("at most one stationary distribution", "n_stationary <= 1"),
                    c("one state", "recurrent(4)"), c("absorbing state", "absorbing(5)"), c("period", "period(3) == 1"),
                    c("mean return time", "mean_return(2) == 3.5"), c("can be reached", "1 -> 3"), c("communicate", "1 <-> 2"),
                    c("transition probability", "P(X1 = 5 | X0 = 4) == 0.9"), c("a path", "P(X0 = 3, X1 = 4, X2 = 4) == 0.05"),
                    c("a stationary distribution", "stationary(0, 0, 0, 0.4, 0.6, 0)"),
                    c("the Markov property", "independent(X1, X3 | X2 = 3)"),
                    c("for all chains: if … then", "if irreducible then all_recurrent"),
                    c("for some state", "aperiodic(i) for some i"),
                    c("the fewest steps from i to j", "if i -> j then steps(i, j) < r"))))

# Hjælpen som sammenklappelig boks (samme mønster som input_section). target er feltets fulde id
mc_help_box <- function(title, groups, target, link = NULL) {
  tags$details(class = "input-section mc-help",
    tags$summary(tags$span(class = "input-section-title", title)),
    tags$div(class = "input-section-body",
      link,
      lapply(groups, function(g) tags$section(class = "mc-help-group",
        tags$h4(class = "mc-help-title", g$title),
        if (!is.null(g$hint)) tags$p(class = "mc-help-hint", g$hint),
        lapply(g$items, function(it) tags$div(class = "mc-help-item",
          tags$div(class = "mc-help-text", tags$span(it[1]),
            tags$button(type = "button", class = "btn btn-sm btn-outline-primary mc-insert", `data-target` = target,
                        `data-text` = it[2], `aria-label` = paste("Insert", it[2]), "Insert")),
          tags$code(class = if (grepl("\n", it[2])) "mc-help-ex mc-help-block" else "mc-help-ex", it[2])))))))
}

# Sådan er input læst: rækkerne fra mc_view_scenario/mc_view_claims som HTML. Al brugertekst escapes af htmltools
# diagram: UI (plotOutput), der sættes ind i rækken med diagram = TRUE (Markovkædens matrix)
mc_view_ui <- function(rows, title, diagram = NULL) {
  if (!length(rows)) return(NULL)
  tags$div(class = "mc-view", `aria-live` = "polite",
    tags$div(class = "mc-view-head", title),
    lapply(rows, function(r) {
      nr <- if (!is.null(r$nr)) tags$span(class = "mc-view-nr", sprintf("(%s)", r$nr))
      if (!is.null(r$error)) {
        return(tags$div(class = "mc-view-row mc-view-error", nr,
          tags$div(tags$strong("Cannot read:"), " ", if (nzchar(r$raw %||% "")) tags$code(r$raw),
                   tags$div(class = "mc-view-note", r$error))))
      }
      tags$div(class = "mc-view-row", nr,
        tags$div(
          if (!is.null(r$tex)) tags$span(class = "mc-view-tex", sprintf("\\(%s\\)", r$tex)),
          if (!is.null(r$note)) tags$span(class = "mc-view-note", r$note),
          if (!is.null(r$unknown)) tags$div(class = "mc-view-note mc-view-warn", tags$strong("Unknown:"),
            sprintf(" %s is not in the scenario.", paste(r$unknown, collapse = ", "))),
          if (!is.null(r$table)) tags$div(class = "mc-view-table-wrap", tags$table(class = "mc-view-table",
            tags$thead(tags$tr(lapply(names(r$table), function(h) tags$th(if (grepl("^c[0-9]+$", h)) "" else h)))),
            tags$tbody(lapply(seq_len(nrow(r$table)), function(i) tags$tr(lapply(r$table[i, ], function(v) tags$td(v))))))),
          if (isTRUE(r$diagram)) diagram))
    }))
}

mod_mc_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The scenario",
        mc_template_menu(ns),
        textAreaInput(ns("scen"), "Variables, distributions and independence (one per line)", MC_EXAMPLE_SCEN, rows = 5,
                      resize = "vertical"),
        uiOutput(ns("view_scen")),
        mc_help_box("How to write the scenario", MC_HELP_SCEN, ns("scen"))),
      input_section("The statements",
        textAreaInput(ns("claims"), "One claim per line, with the number from the problem", MC_EXAMPLE_CLAIMS, rows = 10,
                      resize = "vertical"),
        uiOutput(ns("view_claims")),
        mc_help_box("How to write statements", MC_HELP_CLAIMS, ns("claims"),
          link = tags$p(class = "mc-help-hint", "From the words in the problem to a claim: see the note ",
                        tags$a(href = "#", class = "note-jump", `data-note` = "mc-oversaet", "From the text to a claim", .noWS = "after"), "."))),
      input_section("Simulation", open = FALSE, hint = "only when there is no exact method",
        layout_columns(col_widths = c(6, 6), num_input(ns("N"), "Number N", "1000000"),
                       num_input(ns("seed"), "Seed", "1")),
        tags$p(class = "input-hint",
               "The same seed gives the same result. A larger N gives fewer \"uncertain\", but takes longer.")),
      input_hint),
    note_ids = c("mc-oversaet", "mc-regler", "mc-tjek", "mc-haendelser", "mc-markov", "mc-faelder"),
    intro = "For \"List uden argumenter alle korrekte udsagn\" (list, without arguments, all correct statements). Write the scenario once and each statement as a claim. Each statement gets a verdict: certainly true, certainly false or uncertain, with the basis (exact or simulation). With events (A, B, C and only some probabilities known), a statement is true if it necessarily holds. With a Markov chain, either P is given, or the statements must hold for all finite chains."
  )
}

mod_mc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      N <- parse_int(input$N, "N", 1000)
      if (N > 1e7) stop("N must be at most 10,000,000.", call. = FALSE)
      solve_mc(input$scen, input$claims, N = N, seed = parse_int(input$seed, "Seed"))
    })) |> debounce(800)
    bind_result(output, res)
    # Skabelonen sættes ind nederst i feltet. Intet slettes, heller ikke eksemplet
    observeEvent(input$tmpl, {
      cur <- sub("\\s+$", "", input$scen %||% "")
      t <- MC_TEMPLATES[[input$tmpl]]$text
      req(t)
      t <- mc_fill_template(t, cur)
      updateTextAreaInput(session, "scen", value = if (nzchar(cur)) paste0(cur, "\n", t) else t)
      cl <- MC_TEMPLATES[[input$tmpl]][["claims"]]
      if (!is.null(cl)) {
        cc <- sub("\\s+$", "", input$claims %||% "")
        updateTextAreaInput(session, "claims", value = if (nzchar(cc)) paste0(cc, "\n", cl) else cl)
      }
    })
    # Under felterne: sådan er input læst. Uafhængigt af resultatet og uden beregning af påstandene
    scen_d <- reactive(input$scen) |> debounce(300)
    claims_d <- reactive(input$claims) |> debounce(300)
    output$view_scen <- renderUI(mc_view_ui(tryCatch(mc_view_scenario(scen_d()),
      error = function(e) list(list(error = conditionMessage(e), raw = ""))), "Read as",
      diagram = plotOutput(session$ns("view_diagram"), height = "220px")))
    # Markovkædens diagram under matricen (kun når rækkerne summer til 1)
    output$view_diagram <- renderPlot({
      sc <- tryCatch(mkc_scenario(scen_d()), error = function(e) NULL)
      req(!is.null(sc), sc$mode == "A")
      markov_diagram(sc$P, sc$states, markov_structure(sc$P))
    }, res = 96)
    output$view_claims <- renderUI(mc_view_ui(tryCatch(mc_view_claims(claims_d(), scen_d()),
      error = function(e) list(list(error = conditionMessage(e), raw = ""))), "Read as"))
  })
}

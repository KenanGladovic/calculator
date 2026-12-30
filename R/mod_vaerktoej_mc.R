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

# Skabelonerne til knappen "Insert template". De sættes ind nederst i feltet, og intet slettes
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
}"))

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

# Et eksempel med tredje element "block" vises over flere linjer
mc_help_table <- function(title, rows) {
  tags$div(class = "input-hint cond-help mc-help",
    tags$strong(title),
    tags$table(class = "cond-table", lapply(rows, function(r) {
      tags$tr(tags$td(r[1]), tags$td(tags$code(class = if (length(r) > 2) "mc-block", r[2])))
    })))
}

mod_mc_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The scenario",
        mc_template_menu(ns),
        textAreaInput(ns("scen"), "Variables, distributions and independence (one per line)", MC_EXAMPLE_SCEN, rows = 5,
                      resize = "vertical"),
        uiOutput(ns("parsed")),
        mc_help_table("How to write the scenario", list(
          c("distribution ([IPSR]'s parameters)", "X ~ N(2, 9)   Y ~ Poisson(1)"),
          c("own PMF", "X ~ pmf(c(-1, 0, 1), c(0.2, 0.3, 0.5))"),
          c("own PDF or CDF", "X ~ pdf(3*x^2, 0, 1)   X ~ cdf(x^3/8, 0, 2)"),
          c("PDF or CDF in pieces: 'formula, condition' on each line (otherwise = the rest)",
            "X cdf:\n  0, x <= 0\n  x^3/8, 0 < x < 2\n  1, x >= 2", "block"),
          c("derived variable in pieces, ending with }", "Y = {\n  1, X <= 1\n  0, X > 1\n}", "block"),
          c("joint table: first line the y values, then each x value with its row of probabilities",
            "(X, Y) table:\n      -1    0    2\n0     0.5   0    0.14\n1     0.04  0.2  0.08\n2     0.03  0.01 0", "block"),
          c("joint table in one line (row by row)", "(X, Y) ~ table(x = c(0, 1), y = c(0, 1), p = c(...))"),
          c("derived variable (|Y| = abs(Y))", "Z = X * |Y|   Z = X * abs(Y)"),
          c("independence (must be written)", "independent: X, Y, Z"),
          c("unknown parameter (Greek letters allowed)", "parameter σ > 0   parameter p in (0, 1)   parameter μ in R"),
          c("integer or n → ∞", "parameter n integer >= 1   parameter n large")))),
      input_section("The statements",
        textAreaInput(ns("claims"), "One claim per line, with the number from the problem", MC_EXAMPLE_CLAIMS, rows = 10,
                      resize = "vertical"),
        mc_help_table("How to write statements", list(
          c("comparison", "E(X^2) == 1   Var(2*X - Y) == 3"),
          c("probability and given", "P(X > 0)   P(X == 1 | Y == 0)"),
          c("or, and", "P(X == 2 or Y == -1)   P(X > 0 and Y > 0)"),
          c("distribution", "X - Y ~ N(2, 8)   Y ~ Bernoulli(1/2)"),
          c("Cov, correlation, quantile", "Cov(X, Y) < 0   cor(X, Z) > 0   quantile(Z, 0.5) == 0"),
          c("positively, negatively correlated, uncorrelated", "cor(X, Y) > 0   cor(X, Y) < 0   cor(X, Y) == 0"),
          c("independent, same distribution", "independent(X, Y)   same(X, Y/2)"),
          c("continuous, discrete", "continuous(X^2 + Y^2)   discrete(W)"),
          c("range", "R(Z) == {0, 1, 2, 4}   R(X) == (0, Inf)"),
          c("mean of n copies", "P(mean_n(Y, n) > 2) > 0.9"),
          c("unbiased estimate of 1/θ (with parameter theta in the scenario)", "E(V/6) == 1/theta"))),
        tags$p(class = "input-hint",
               "Inside P(), | means \"given\". Write \"or\" and \"and\" as words. \"… is an estimate\" cannot be checked: an estimate must not contain the unknown parameter, so θ²·V/6 is not one. Conceptual statements (e.g. about the p-value) cannot be written as claims: see the note \"Multiple choice: typical traps\".")),
      input_section("Simulation", open = FALSE, hint = "only when there is no exact method",
        layout_columns(col_widths = c(6, 6), num_input(ns("N"), "Number N", "1000000"),
                       num_input(ns("seed"), "Seed", "1")),
        tags$p(class = "input-hint",
               "The same seed gives the same result. A larger N gives fewer \"uncertain\", but takes longer.")),
      input_hint),
    note_ids = c("mc-tjek", "mc-faelder"), plot = FALSE,
    intro = "For \"List uden argumenter alle korrekte udsagn\" (list, without arguments, all correct statements). Write the scenario once and each statement as a claim. Each statement gets a verdict: certainly true, certainly false or uncertain, with the basis (exact or simulation)."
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
    })
    # Under feltet: hvad blokkene blev læst som (fejl vises i resultatet)
    output$parsed <- renderUI({
      info <- tryCatch(mc_scenario_blocks(norm_math(input$scen %||% ""))$info, error = function(e) NULL)
      if (!length(info)) return(NULL)
      tags$div(class = "input-hint mc-parsed", tags$strong("Read as:"), lapply(info, function(t) tags$div(tags$code(t))))
    })
  })
}

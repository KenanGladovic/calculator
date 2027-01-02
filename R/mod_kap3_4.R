# Kapitel 3 og 4: moduler --------------------------------------------------------

# Forklaringer i almindeligt sprog af fordelingen og af det valgte "Compute" ------------------

# Tal fra et inputfelt til brug i forklaringen. Kan feltet ikke læses, bruges symbolet.
help_num <- function(txt, symbol, shift = 0) {
  v <- tryCatch(parse_num(txt, symbol), error = function(e) NA)
  if (is.na(v)) return(if (shift == 0) symbol else sprintf("%s %s %d", symbol, if (shift < 0) "−" else "+", abs(shift)))
  fmt_txt(v + shift)
}

dist_about_tag <- function(spec) {
  if (is.null(spec$about)) return(NULL)
  tags$p(class = "input-hint dist-about", spec$about)
}

query_help_tag <- function(txt) {
  tags$div(class = "query-help", HTML(txt))
}

# Påmindelse om fiaskoer/forsøg for Geometric og Pascal
fail_note <- function(dist) {
  if (isTRUE(R_FUNS[[dist]]$star)) " Remember: R counts the number of failures, [IPSR] counts the number of trials." else ""
}

disc_query_help <- function(query, x, a, b, dist = "binomial", q = "", a_strict = FALSE, b_strict = FALSE) {
  if (query == "between") {
    A <- help_num(a, "a"); B <- help_num(b, "b")
    lo <- if (a_strict) help_num(a, "a", 1) else A          # mindste heltal med i intervallet
    hi <- if (b_strict) help_num(b, "b", -1) else B
    lo1 <- if (a_strict) A else help_num(a, "a", -1)         # tallet lige under
    return(sprintf("<b>%s %s X %s %s.</b> X only takes integer values, so these are the values %s, …, %s. Computed as \\(F(%s) - F(%s)\\): everything up to and including %s minus everything up to and including %s. Check the limits in the problem: &lt; means that the number is not included. In R: <code>%s - %s</code>.%s",
                   A, if (a_strict) "&lt;" else "≤", if (b_strict) "&lt;" else "≤", B, lo, hi, hi, lo1, hi, lo1,
                   r_call(dist, "cdf", hi), r_call(dist, "cdf", lo1), fail_note(dist)))
  }
  if (query == "pmf") {
    return("<b>Whole PMF.</b> \\(P(X = k)\\) for every value \\(k\\), one block per \\(k\\), and a check that the probabilities sum to 1. Best for small \\(n\\) (at most 5). In R: the d function with a vector, e.g. <code>dbinom(0:2, 2, 2/3)</code>.")
  }
  if (query == "quantile") {
    return(sprintf("<b>Discrete quantile.</b> The smallest value x where P(X ≤ x) reaches at least %s. Used e.g. for \"how many throws are needed before the probability is at least 1/2?\". Since F jumps, you rarely hit q exactly, so you take the first value above. In R: <code>%s</code>.%s",
                   help_num(q, "q"), r_call(dist, "q"), fail_note(dist)))
  }
  X <- help_num(x, "x"); Xm <- help_num(x, "x", -1); Xp <- help_num(x, "x", 1)
  A <- help_num(a, "a"); Am <- help_num(a, "a", -1); B <- help_num(b, "b")
  switch(query,
    eq = sprintf("<b>Exactly %s.</b> The probability that X is exactly %s. This is the probability mass function (PMF) at %s, i.e. the height of one bar. In R: <code>%s</code>.%s",
                 X, X, X, r_call(dist, "pdf"), fail_note(dist)),
    le = sprintf("<b>At most %s</b> (%s or less). This is the cumulative distribution function (CDF) at %s: \\(F(%s) = P(X \\le %s)\\), the sum of all bars up to and including %s. In R: <code>%s</code>.%s",
                 X, X, X, X, X, X, r_call(dist, "cdf"), fail_note(dist)),
    lt = sprintf("<b>Less than %s</b> (%s does not count). X only takes integer values, so this is the same as at most %s, i.e. \\(F(%s)\\). The difference from \\(P(X \\le %s)\\) is exactly \\(P(X = %s)\\).",
                 X, X, Xm, Xm, X, X),
    ge = sprintf("<b>At least %s</b> (%s or more). Computed with the complement: everything minus what is at most %s, i.e. \\(1 - F(%s)\\).",
                 X, X, Xm, Xm),
    gt = sprintf("<b>More than %s</b> (%s does not count), i.e. at least %s. Computed as \\(1 - F(%s)\\).", X, X, Xp, X),
    between = sprintf("<b>From %s up to and including %s.</b> The sum of the bars %s, …, %s. Computed as \\(F(%s) - F(%s)\\): everything up to and including %s minus everything up to and including %s.",
                      A, B, A, B, B, Am, B, Am)
  )
}

cont_query_help <- function(query, x, a, b, q, s, t, dist = "normal") {
  X <- help_num(x, "x"); A <- help_num(a, "a"); B <- help_num(b, "b"); Q <- help_num(q, "q")
  S <- help_num(s, "s"); Tt <- help_num(t, "t")
  ST <- tryCatch(fmt_txt(parse_num(s, "s") + parse_num(t, "t")), error = function(e) "s + t")
  sd_note <- if (dist == "normal") " R wants the standard deviation σ, not the variance σ²." else ""
  switch(query,
    le = sprintf("<b>At most %s.</b> The area under the PDF to the left of %s. This is the cumulative distribution function (CDF) \\(F(%s)\\). For continuous variables \\(P(X = %s) = 0\\), so \\(P(X < %s)\\) gives the same. In R: <code>%s</code>.%s",
                 X, X, X, X, X, r_call(dist, "cdf"), sd_note),
    gt = sprintf("<b>More than %s.</b> The area to the right of %s, i.e. \\(1 - F(%s)\\). In R: <code>1 - %s</code>.%s", X,
                 X, X, r_call(dist, "cdf"), sd_note),
    between = sprintf("<b>Between %s and %s.</b> The area under the PDF between the two limits: \\(F(%s) - F(%s)\\). Whether the limits are included does not matter for continuous variables.",
                      A, B, B, A),
    quantile = sprintf("<b>Quantile, the other way round.</b> Here you know the probability and look for x: the value below which a proportion %s of the distribution lies. E.g. q = 0.5 is the median, and q = 0.975 is the value that only 2.5 %% lies above. In R: <code>%s</code>.%s",
                       Q, r_call(dist, "q"), sd_note),
    cond = sprintf("<b>Conditional: given that X > %s.</b> You already know that X is greater than %s, and ask how likely it is that X is also greater than %s. E.g.: a light bulb still works at time %s. What is the chance that it also works at time %s, i.e. lasts %s more? For the exponential distribution the answer is the same as \\(P(X > %s)\\) (the memoryless property).",
                   S, S, ST, S, ST, Tt, Tt)
  )
}

# Diskrete standardfordelinger ------------------------------------------------------
mod_disc_ui <- function(id) {
  ns <- NS(id)
  choices <- setNames(names(DISC_DISTS), vapply(DISC_DISTS, `[[`, "", "label"))
  calc_page(ns,
    tagList(
      selectInput(ns("dist"), "Distribution", choices, selected = "binomial"),
      uiOutput(ns("about")),
      uiOutput(ns("params")),
      find_param_ui(ns("find")),
      selectInput(ns("query"), "Compute", DISC_QUERIES, selected = "ge"),
      conditionalPanel(cond_js(ns, "query", c("eq", "le", "lt", "ge", "gt")), num_input(ns("x"), "x", "3")),
      # Intervallet skrives som i opgaven: a < X ≤ b, med < eller ≤ ved hver grænse
      conditionalPanel(cond_js(ns, "query", "between"), interval_row_ui(ns, "2", "4")),
      conditionalPanel(cond_js(ns, "query", "quantile"), num_input(ns("q"), "q (probability)", "0.5")),
      uiOutput(ns("query_help")),
      input_hint
    ),
    note_ids = c("diskrete-fordelinger", "cdf", "r-diskret"),
    intro = "Binomial, Poisson, Geometric and the other discrete special distributions: probabilities, quantiles, expected value and variance. Choose the distribution and what to compute."
  )
}

mod_disc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$params <- renderUI(dist_param_inputs(session$ns, DISC_DISTS[[input$dist]]))
    find_param_server("find", dist = reactive(req(input$dist)), raw = reactive(read_dist_params(input, DISC_DISTS[[input$dist]])),
                      set = function(par, text) updateTextInput(session, paste0("par_", par), value = text),
                      dists = intersect(names(DISC_DISTS), names(FIND_PARAMETER)))
    output$about <- renderUI(dist_about_tag(DISC_DISTS[[input$dist]]))
    output$query_help <- renderUI({
      req(input$query, input$dist)
      query_help_tag(disc_query_help(input$query, input$x, input$a, input$b, input$dist, input$q,
                                     identical(input$a_op, "lt"), identical(input$b_op, "lt")))
    })
    res <- reactive({
      req(input$dist)
      safe_solve({
        spec <- DISC_DISTS[[input$dist]]
        raw <- read_dist_params(input, spec)
        P <- parse_params(spec, raw)
        q <- input$query
        solve_disc(input$dist, P, q,
                   x = if (!q %in% c("between", "quantile", "pmf")) parse_num(input$x, "x") else NA,
                   a = if (q == "between") parse_num(input$a, "a") else NA,
                   b = if (q == "between") parse_num(input$b, "b") else NA,
                   q = if (q == "quantile") parse_num(input$q, "q") else NA,
                   a_strict = identical(input$a_op, "lt"), b_strict = identical(input$b_op, "lt"),
                   # Brøker i mellemregningerne, når en parameter er skrevet som brøk (p = 2/3)
                   frac = any(grepl("/", unlist(raw), fixed = TRUE)))
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

# Egen diskret fordeling ---------------------------------------------------------------
mod_custom_disc_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The distribution",
        radioButtons(ns("mode"), NULL,
                     c("Table: x and P(X = x)" = "liste", "Formula with c" = "formel", "Step CDF: x and F(x)" = "cdf"),
                     selected = "liste"),
        # Hver måde har sine egne felter, så feltnavnene altid siger præcis, hvad der tastes
        conditionalPanel(cond_js(ns, "mode", "liste"),
          layout_columns(col_widths = c(5, 7),
            textInput(ns("xs_l"), "x", "-1, 0, 1"),
            textInput(ns("probs"), "P(X = x)", "0.2, 0.3, 0.5")),
          tags$p(class = "input-hint", "Write the values in the same order in both fields.")),
        conditionalPanel(cond_js(ns, "mode", "formel"),
          textInput(ns("xs_f"), "x", "1:4"),
          textInput(ns("p_expr"), "P(X = x) =", "c*x"),
          tags$p(class = "input-hint", "c is found so that the probabilities sum to 1. 1:4 means 1, 2, 3, 4.")),
        conditionalPanel(cond_js(ns, "mode", "cdf"),
          layout_columns(col_widths = c(5, 7),
            textInput(ns("xs_c"), "x (spring)", "0, 1, 2"),
            textInput(ns("Fv"), "F(x)", "0.2, 0.7, 1")),
          tags$p(class = "input-hint", "Read F just after each jump. P(X = x) is the height of the jump."))
      ),
      input_section("Questions",
        question_rows_ui(ns, CDISC_QUESTIONS,
          hint = "E[X], Var(X) and σ are always given. Add only what the problem asks. Write in x, e.g. x > 0, x == 1 | x == 4 or x^2.")),
      input_hint
    ),
    note_ids = c("pmf", "cdf", "middelvaerdi", "varians", "funktion-sv", "betinget"),
    intro = "For problems where \\(X\\) has a given PMF, e.g. a table such as \\(P(X = -1) = 0.2\\), \\(P(X = 0) = 0.3\\), \\(P(X = 1) = 0.5\\), or \\(P(X = x) = cx\\). Gives \\(E[X]\\) and \\(\\operatorname{Var}(X)\\), and what you add under Questions."
  )
}

CDISC_QUESTIONS <- list(
  prob = list(label = "Probability P(A)", a = c("A:", "e.g. x > 0")),
  cond = list(label = "Conditional P(A | B)", a = c("A:", "e.g. x == 1"), b = c("given B:", "e.g. x > 0")),
  eg   = list(label = "E[g(X)] and Var(g(X))", a = c("g(x) =", "e.g. x^2 or x + 8")),
  dist = list(label = "Distribution of Y = g(X)", a = c("g(x) =", "e.g. abs(x)"))
)

mod_custom_disc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, CDISC_QUESTIONS)
    res <- reactive({
      safe_solve({
        switch(input$mode,
          liste = solve_custom_disc(parse_vec(input$xs_l, "x"), "liste", probs = parse_vec(input$probs, "P(X = x)"),
                                    questions = qs()),
          cdf = solve_custom_disc(parse_vec(input$xs_c, "x"), "cdf", probs = parse_vec(input$Fv, "F(x)"),
                                  questions = qs()),
          solve_custom_disc(parse_vec(input$xs_f, "x"), "formel", p_expr = input$p_expr, questions = qs()))
      })
    }) |> debounce(400)
    bind_result(output, res)
  })
}

# Kontinuerte standardfordelinger ---------------------------------------------------------
mod_cont_ui <- function(id) {
  ns <- NS(id)
  choices <- setNames(names(CONT_DISTS), vapply(CONT_DISTS, `[[`, "", "label"))
  calc_page(ns,
    tagList(
      selectInput(ns("dist"), "Distribution", choices, selected = "normal"),
      uiOutput(ns("about")),
      uiOutput(ns("params")),
      find_param_ui(ns("find")),
      selectInput(ns("query"), "Compute", CONT_QUERIES),
      conditionalPanel(cond_js(ns, "query", c("le", "gt")), num_input(ns("x"), "x", "1.5")),
      conditionalPanel(cond_js(ns, "query", "between"), interval_row_ui(ns, "-1", "1", "lt", "lt")),
      conditionalPanel(cond_js(ns, "query", "quantile"), num_input(ns("q"), "q (probability)", "0.975")),
      conditionalPanel(cond_js(ns, "query", "cond"),
        layout_columns(col_widths = c(6, 6), num_input(ns("s"), "s", "1"), num_input(ns("t"), "t", "2"))),
      uiOutput(ns("query_help")),
      input_hint
    ),
    note_ids = c("uniform", "eksponential", "normal", "gamma", "gamma-funktion", "r-kontinuert"),
    intro = "Uniform, exponential, normal and gamma: \\(P(X \\le x)\\), tail probabilities, intervals, quantiles and the memoryless property."
  )
}

mod_cont_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$params <- renderUI(dist_param_inputs(session$ns, CONT_DISTS[[input$dist]]))
    find_param_server("find", dist = reactive(req(input$dist)), raw = reactive(read_dist_params(input, CONT_DISTS[[input$dist]])),
                      set = function(par, text) updateTextInput(session, paste0("par_", par), value = text),
                      dists = intersect(names(CONT_DISTS), names(FIND_PARAMETER)))
    output$about <- renderUI(dist_about_tag(CONT_DISTS[[input$dist]]))
    output$query_help <- renderUI({
      req(input$query, input$dist)
      query_help_tag(cont_query_help(input$query, input$x, input$a, input$b, input$q, input$s, input$t, input$dist))
    })
    res <- reactive({
      req(input$dist)
      safe_solve({
        spec <- CONT_DISTS[[input$dist]]
        P <- parse_params(spec, read_dist_params(input, spec))
        q <- input$query
        solve_cont(input$dist, P, q,
                   x = if (q %in% c("le", "gt")) parse_num(input$x, "x") else NA,
                   a = if (q == "between") parse_num(input$a, "a") else NA,
                   b = if (q == "between") parse_num(input$b, "b") else NA,
                   q = if (q == "quantile") parse_num(input$q, "q") else NA,
                   s = if (q == "cond") parse_num(input$s, "s") else NA,
                   t = if (q == "cond") parse_num(input$t, "t") else NA,
                   a_strict = !identical(input$a_op, "le"), b_strict = !identical(input$b_op, "le"))
      })
    }) |> debounce(300)
    bind_result(output, res)
  })
}

# Kontinuert variabel med given PDF -----------------------------------------------------------------------------
# Hjælpen under PDF-feltet, ens på Egen tæthed og Transformation
PDF_HINT <- tags$p(class = "input-hint",
  "Infinity: write Inf or -Inf. Outside the interval f(x) = 0. Piecewise: one piece per line, e.g. x + 1 if -1 < x <= 0. Then From and To are found from the pieces.")

pdf_field <- function(ns, f) textAreaInput(ns("f"), "PDF f(x) (c is found automatically)", f, rows = 2, resize = "vertical")

density_inputs <- function(ns, f = "c*x^2", lo = "0", hi = "1") {
  tagList(
    pdf_field(ns, f),
    layout_columns(col_widths = c(6, 6),
      num_input(ns("lo"), "From", lo), num_input(ns("hi"), "To", hi)),
    PDF_HINT
  )
}

params_section <- function(ns, check = TRUE) {
  input_section("Symbolic parameters", open = FALSE, hint = "λ, α, θ …",
    textInput(ns("consts"), "Parameters with test values", "", placeholder = "e.g. lambda = 2, alpha = 3"),
    if (check) textInput(ns("check"), "Check your symbolic answer (optional)", "", placeholder = "e.g. 1/lambda"),
    tags$p(class = "input-hint",
           "Write the parameters as names in f(x), e.g. lambda*exp(-lambda*x). The formulas are shown with the symbol, and the numbers are computed with the test value. Write your own answer as an expression in the parameters, and the app checks whether it gives the same number. Try two different test values."))
}

mod_custom_cont_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The distribution",
        radioButtons(ns("mode"), NULL, c("PDF f(x)" = "pdf", "CDF F(x)" = "cdf"), inline = TRUE),
        conditionalPanel(cond_js(ns, "mode", "pdf"),
          pdf_field(ns, "c*x^2")),
        conditionalPanel(cond_js(ns, "mode", "cdf"),
          textInput(ns("Fx"), "CDF F(x) for x in R_X", "x^3"),
          tags$p(class = "input-hint", "The PDF is found as f(x) = F'(x) by symbolic differentiation.")),
        layout_columns(col_widths = c(6, 6), num_input(ns("lo"), "From", "0"), num_input(ns("hi"), "To", "1")),
        PDF_HINT
      ),
      input_section("Questions",
        question_rows_ui(ns, CCONT_QUESTIONS,
          hint = "c, E[X], Var(X), σ and F(x) as a formula are always given. Add only what the problem asks. Write in x, e.g. x > 1/2 or x^2.")),
      params_section(ns),
      input_hint
    ),
    note_ids = c("pdf", "kont-middel", "median", "betinget", "delvis-integration"),
    intro = "For problems of the type \\(f(x) = cx^2\\) on \\((0, 1)\\) or \\(F(x) = x^3\\). Gives \\(c\\), \\(E[X]\\), \\(\\operatorname{Var}(X)\\) and \\(F(x)\\) as a formula, and what you add under Questions: probabilities, median, \\(E[g(X)]\\) and conditional probabilities."
  )
}

CCONT_QUESTIONS <- list(
  interval = list(label = "Probability P(a < X < b)", a = c("a:", "e.g. 1/2"), b = c("b:", "e.g. 1")),
  point    = list(label = "F(x) at a point", a = c("x =", "e.g. 0.5")),
  quantile = list(label = "Quantile or median", a = c("q =", "0.5 = median")),
  eg       = list(label = "E[g(X)] and Var(g(X))", a = c("g(x) =", "e.g. 1/x or x^2")),
  prob     = list(label = "Probability of an event P(A)", a = c("A:", "e.g. x > 1/2")),
  cond     = list(label = "Conditional P(A | B)", a = c("A:", "e.g. x > 3/4"), b = c("given B:", "e.g. x > 1/2")),
  cov      = list(label = "Covariance Cov(U, V)", a = c("U =", "e.g. x"), b = c("V =", "e.g. abs(x)"))
)

mod_custom_cont_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, CCONT_QUESTIONS)
    res <- reactive({
      safe_solve({
        K <- parse_consts(input$consts)
        lo <- parse_num_c(input$lo, "From", K); hi <- parse_num_c(input$hi, "To", K)
        args <- list(questions = qs(), consts = K, check_expr = input$check)
        if (input$mode == "cdf") do.call(solve_custom_cont_cdf, c(list(input$Fx, lo, hi), args))
        else do.call(solve_custom_cont, c(list(input$f, lo, hi), args))
      })
    }) |> debounce(500)
    bind_result(output, res)
  })
}

# Transformation Y = g(X) --------------------------------------------------------------------
mod_transform_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("X",
        selectInput(ns("xdist"), "X follows",
                    c(setNames(names(CONT_DISTS), vapply(CONT_DISTS, `[[`, "", "label")), "Given PDF f_X(x)" = "egen"),
                    selected = "exponential"),
        uiOutput(ns("xparams")),
        conditionalPanel(cond_js(ns, "xdist", "egen", negate = TRUE),
          tags$p(class = "input-hint",
                 "If the parameter is a letter in the problem, e.g. Exponential(λ), write its name: lambda.")),
        conditionalPanel(cond_js(ns, "xdist", "egen"), density_inputs(ns, "4*x^3", "0", "1"))),
      input_section("The transformation",
        textInput(ns("g"), "Y = g(x)", "exp(2*x)"),
        textInput(ns("h"), "Inverse x = h(y) (optional)", "", placeholder = "e.g. log(y)/2"),
        tags$p(class = "input-hint",
               "The inverse is found automatically when x appears only once in g(x). Otherwise you can write it here. If it rounds up to an integer, write ceiling(x) (or paste ⌈x⌉): then Y is discrete, and the page gives the PMF.")),
      input_section("Questions",
        question_rows_ui(ns, TRANS_QUESTIONS,
          hint = "f_Y(y), the range, F_Y(y), a known distribution and E[Y], Var(Y) are always given.")),
      params_section(ns, check = FALSE),
      input_hint
    ),
    note_ids = c("transformation", "kont-middel"),
    intro = "For problems of the type \"Let \\(X \\sim \\text{Exponential}(3)\\) and \\(Y = e^{2X}\\). Find \\(f_Y(y)\\)\". Steps 1–7 follow the seven points on Kiderlen's slide. Gives \\(f_Y(y)\\) as a final expression with \"0 otherwise\", the range, \\(F_Y(y)\\), and whether \\(Y\\) has a known special distribution. Non-monotone g, such as x² and |x|, are split up automatically. If it rounds up (ceiling(x)), Y is discrete: then the PMF is shown, and whether Y is geometric."
  )
}

TRANS_QUESTIONS <- list(
  point = list(label = "f_Y and F_Y at a point", a = c("y =", "e.g. 2")),
  prob  = list(label = "Probability P(A) or P(A | B)", a = c("A:", "e.g. y > 7"), b = c("given B:", "optional, e.g. x > 6"))
)

# Startværdier for X's parametre, så eksemplet er opgaven fra 17/18: X ~ Exponential(3)
TRANS_X_DEFAULTS <- list(exponential = list(lambda = "3"))

mod_transform_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    spec_for <- function(d) {
      spec <- CONT_DISTS[[d]]
      for (nm in names(TRANS_X_DEFAULTS[[d]])) spec$params[[nm]]$default <- TRANS_X_DEFAULTS[[d]][[nm]]
      spec
    }
    output$xparams <- renderUI({
      req(input$xdist)
      if (input$xdist == "egen") return(NULL)
      dist_param_inputs(session$ns, spec_for(input$xdist))
    })
    qs <- question_rows_server(input, session, TRANS_QUESTIONS)
    res <- reactive({
      safe_solve({
        req(input$xdist)
        K <- parse_consts(input$consts)
        if (input$xdist == "egen") {
          K <- auto_consts(c(input$f, input$lo, input$hi), K)
          f <- input$f; lo <- parse_num_c(input$lo, "From", K); hi <- parse_num_c(input$hi, "To", K)
        } else {
          # En parameter må være et navn, fx lambda. Så står den som symbol i svaret
          spec <- spec_for(input$xdist)
          sp <- split_params(spec, read_dist_params(input, spec), K)
          K <- sp$consts
          d <- cont_density_expr(input$xdist, sp$P, K)
          f <- d$f; lo <- d$lo; hi <- d$hi
        }
        pts <- Filter(function(q) q$type == "point" && nzchar(trimws(q$a)), qs())
        y0 <- if (length(pts)) parse_num(pts[[1]]$a, "y") else NA
        # Y = ceiling(x) eller floor(x) giver en diskret Y med PMF i stedet for en tæthed
        r <- if (is_round_transform(input$g)) solve_round_transform(f, lo, hi, input$g, consts = K)
             else solve_transform(f, lo, hi, input$g, input$h, y0 = y0, consts = K)
        add_transform_probs(r, f, lo, hi, input$g, qs(), K)
      })
    }) |> debounce(500)
    bind_result(output, res)
  })
}

# To uafhængige variable --------------------------------------------------------------------
mod_twoindep_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("X", dist_picker_ui(ns("X"), NULL, selected = "liste", cont = FALSE, allow_list = TRUE,
                                        list_x = "0, 1, 2", list_p = "0.2, 0.3, 0.5", var = "X")),
      input_section("Y (independent of X)",
                    dist_picker_ui(ns("Y"), NULL, selected = "liste", cont = FALSE, allow_list = TRUE,
                                                         list_x = "0, 1, 2", list_p = "0.4, 0.3, 0.3", var = "Y")),
      input_section("Questions",
        question_rows_ui(ns, TWOINDEP_QUESTIONS,
          hint = "E[X], Var(X), E[Y], Var(Y) and the joint table are always given. Add only what the problem asks. Write in x and y: & is and, | is or.")),
      input_hint
    ),
    note_ids = c("uafh-sv", "saetning-a2", "betinget", "funktion-sv"), plot = FALSE,
    intro = "For problems where \\(X\\) and \\(Y\\) are independent and each has its own PMF. Then \\(P(X = x, Y = y) = P(X = x)P(Y = y)\\). Add questions about events in \\(x\\) and \\(y\\), conditional probabilities, the distribution of \\(Z = g(X, Y)\\) or a covariance."
  )
}

TWOINDEP_QUESTIONS <- list(
  prob = list(label = "Probability P(A)", a = c("A:", "e.g. x < 2 & y > 1")),
  cond = list(label = "Conditional P(A | B)", a = c("A:", "e.g. x == 1"), b = c("given B:", "e.g. x + y >= 0")),
  dist = list(label = "Distribution of Z = g(X, Y)", a = c("Z =", "e.g. x + y or y / x")),
  cov  = list(label = "Covariance Cov(U, V)", a = c("U =", "e.g. 2*x - 5*y"), b = c("V =", "e.g. 7*x + 4*y + 1"))
)

mod_twoindep_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X")
    Y <- dist_picker_server("Y")
    qs <- question_rows_server(input, session, TWOINDEP_QUESTIONS)
    res <- reactive(safe_solve(solve_two_indep(X(), Y(), questions = qs()))) |> debounce(400)
    bind_result(output, res)
  })
}

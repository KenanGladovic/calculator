# Kapitel 6–8: min og maks og summer, normalapproksimation, konfidensinterval og test, estimatorer og MLE, regression, test med kritisk værdi

# Min, maks og summer (kap. 6) ----------------------------------------------------------------
mod_minmax_ui <- function(id) {
  ns <- NS(id)
  fam_ch <- setNames(names(MINMAX_FAMILIES), vapply(MINMAX_FAMILIES, `[[`, "", "label"))
  sum_ch <- setNames(names(SUM_FAMILIES), vapply(SUM_FAMILIES, `[[`, "", "label"))
  calc_page(ns,
    tagList(
      input_section("The problem",
        radioButtons(ns("mode"), NULL,
                     c("Min or max of independent variables" = "minmax", "Sum of independent variables" = "sum",
                                         "Random sum Σ Yᵢ (random number of terms)" = "random")),
        conditionalPanel(cond_js(ns, "mode", "minmax"),
          radioButtons(ns("op"), "Y =", c("min{X₁, …, Xₙ}" = "min", "max{X₁, …, Xₙ}" = "max"), inline = TRUE),
          selectInput(ns("fam"), "Each Xᵢ follows", fam_ch, selected = "exponential"),
          textInput(ns("pars"), "Parameter for each variable", "lambda1, lambda2"),
          textInput(ns("n"), "Or n identical variables: n =", "", placeholder = "empty: one variable per parameter"),
          tags$p(class = "input-hint",
                 "Parameters may be numbers or names (lambda1, p, q), so the answer is given in letters. For n identical variables write one parameter, and n may be a name.")),
        conditionalPanel(cond_js(ns, "mode", "sum"),
          selectInput(ns("sfam"), "Each Xᵢ follows", sum_ch, selected = "gamma"),
          textInput(ns("spars"), "Parameter for each (or number n)", "1, 2"),
          conditionalPanel(cond_js(ns, "sfam", c("binomial", "bernoulli", "gamma", "exponential", "geometric")),
            textInput(ns("sextra"), "Common parameter (p or λ)", "lambda")),
          conditionalPanel(cond_js(ns, "sfam", "normal"), textInput(ns("svar"), "Variance of each", "1, 4")),
          tags$p(class = "input-hint",
                 "Poisson, Binomial, Gamma and Normal: one value per variable. Bernoulli, Exponential and Geometric: the number n of terms.")),
        conditionalPanel(cond_js(ns, "mode", "random"),
          dist_picker_ui(ns("N"), "The number N follows", selected = "binomial", cont = FALSE),
          dist_picker_ui(ns("Y"), "Each Yᵢ follows", selected = "geometric"),
          radioButtons(ns("start"), "The sum starts at", c("i = 1 (N terms)" = "1", "i = 0 (N + 1 led)" = "0"),
                       selected = "0", inline = TRUE))),
      input_hint),
    note_ids = c("saetning-a2", "saetning-b", "minmax-noter"), plot = FALSE,
    intro = "For problems such as \"find the distribution of \\(Y = \\min\\{X_1, X_2\\}\\)\", sums of independent variables (Sætning B, Ugeseddel 8) and random sums \\(\\sum_{i=0}^{X} Y_i\\). The answer is given with the parameters as letters when they are written as names."
  )
}

mod_minmax_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    N <- dist_picker_server("N", defaults = list(n = "10", p = "0.3"), selected = "binomial")
    Y <- dist_picker_server("Y", defaults = list(p = "0.5"), selected = "geometric")
    res <- reactive(safe_solve({
      switch(input$mode,
        minmax = solve_minmax(input$fam, input$pars, input$op, input$n),
        sum = solve_sum(input$sfam, input$spars, input$sextra, input$svar),
        random = solve_random_sum(N(), Y(), as.integer(input$start)))
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Normalapproksimation (kap. 7) ----------------------------------------------------------------
mod_clt_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The problem",
        radioButtons(ns("mode"), NULL,
                     c("Probability for a sum or a mean" = "prob", "Smallest n so that X̄ is close to μ" = "n"))),
      conditionalPanel(cond_js(ns, "mode", "prob"),
        input_section("The sum",
          dist_picker_ui(ns("X"), "Each Xᵢ follows", selected = "poisson"),
          layout_columns(col_widths = c(6, 6), num_input(ns("nn"), "Number of terms n", "1"),
                         selectInput(ns("what"), "The event concerns",
                                     c("the sum S" = "sum", "the sample mean X̄" = "mean"))),
          interval_row_ui(ns, "490", "510", var = "S"),
          tags$p(class = "input-hint",
                 "An empty limit means ±∞. One Poisson(500) is the same as a sum of 500 Poisson(1), so n = 1 is fine."))),
      conditionalPanel(cond_js(ns, "mode", "n"),
        input_section("Requirement",
          layout_columns(col_widths = c(6, 6), num_input(ns("s2"), "Var(Xᵢ) = σ²", "1"),
                         num_input(ns("eps"), "At most ε from μ", "0.4")),
          num_input(ns("conf"), "With certainty", "0.95"),
          checkboxInput(ns("normal"), "Xᵢ are normally distributed (otherwise CLT)", TRUE))),
      input_hint),
    note_ids = c("clt", "saetning-c"),
    intro = "For problems where a sum or a mean of many independent variables is approximated by a normal distribution, e.g. \\(P(490 \\le X \\le 510)\\) for \\(X \\sim \\text{Poisson}(500)\\). Shows the exact value and the approximation with and without continuity correction."
  )
}

mod_clt_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "500"), selected = "poisson")
    res <- reactive(safe_solve({
      if (identical(input$mode, "n")) {
        solve_min_n_mean(parse_num(input$s2, "σ²"), parse_num(input$eps, "ε"), parse_prob(input$conf, "The certainty"),
                         isTRUE(input$normal))
      } else {
        x <- X()
        if (x$kind != "dist") stop("Choose a special distribution.", call. = FALSE)
        a <- opt_num(input$a, "a"); b <- opt_num(input$b, "b")
        solve_clt(x$dist, x$P, parse_int(input$nn, "n", 1), input$what, if (is.na(a)) -Inf else a,
                  if (is.na(b)) Inf else b,
                  input$a_op %||% "le", input$b_op %||% "le")
      }
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Konfidensinterval og test (kap. 8) ----------------------------------------------------------
mod_ttest_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Model",
        selectInput(ns("case"), NULL, setNames(names(TEST_CASES), vapply(TEST_CASES, `[[`, "", "label")))),
      input_section("Data",
        radioButtons(ns("dmode"), NULL, c("The observations" = "data", "x̄, s² and n are given" = "sum"), inline = TRUE),
        conditionalPanel(cond_js(ns, "dmode", "data"),
          textAreaInput(ns("x"), "Observations", "3.93 3.41 3.08 4.72 3.37 4.03 4.82", rows = 3, resize = "vertical")),
        conditionalPanel(cond_js(ns, "dmode", "sum"),
          conditionalPanel(cond_js(ns, "case", "prop", negate = TRUE),
            layout_columns(col_widths = c(4, 4, 4),
              conditionalPanel(cond_js(ns, "case", "var", negate = TRUE), num_input(ns("xbar"), "x̄", "8.26")),
              num_input(ns("s2"), "s²", "4.43"), num_input(ns("n"), "n", "200")),
            tags$p(class = "input-hint", "If the standard deviation s is given, write s² as e.g. 17^2.")),
          conditionalPanel(cond_js(ns, "case", "prop"),
            layout_columns(col_widths = c(6, 6), num_input(ns("k"), "Number of successes k", "515"),
                           num_input(ns("pn"), "Number of trials n", "1000")))),
        conditionalPanel(cond_js(ns, "case", "z"), num_input(ns("sigma2"), "Known variance σ²", "1"))),
      input_section("Test and interval",
        conditionalPanel(cond_js(ns, "case", "var", negate = TRUE),
          layout_columns(col_widths = c(6, 6), num_input(ns("mu0"), "H₀: μ₀ (or p₀) =", "4"),
                         selectInput(ns("alt"), "H₁",
                                     c("≠ (tosidet)" = "ne", "> (ensidet)" = "gt", "< (ensidet)" = "lt"),
                                     selectize = FALSE))),
        layout_columns(col_widths = c(6, 6),
          conditionalPanel(cond_js(ns, "case", "var", negate = TRUE),
                           num_input(ns("alpha"), "Significance level α", "0.05")),
          num_input(ns("conf"), "Confidence level", "0.95")),
        tags$p(class = "input-hint",
               "Leave μ₀ empty to get only the confidence interval. For σ² only the interval is given.")),
      input_hint),
    note_ids = c("konfidensinterval", "hypotesetest", "p-vaerdi"), plot = FALSE,
    intro = "For problems such as \"set up a statistical model and test \\(H_0: \\mu = \\mu_0\\)\" and \"find a 95 % confidence interval\" for \\(\\mu\\), \\(p\\) or \\(\\sigma^2\\). Gives the model, the test statistic, the acceptance region, the p-value and the interval, with explanations in words."
  )
}

mod_ttest_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      case <- input$case
      mu0 <- if (case == "var") NA else opt_num(input$mu0, "μ₀")
      args <- list(case = case, mu0 = mu0, alt = input$alt, alpha = parse_prob(input$alpha, "α"),
                   conf = parse_prob(input$conf, "The confidence level"),
                   sigma2 = if (case == "z") parse_num(input$sigma2, "σ²") else NA)
      if (identical(input$dmode, "data")) {
        args$x <- parse_vec(input$x, "The observations")
      } else if (case == "prop") {
        args$k <- parse_num(input$k, "k"); args$n <- parse_num(input$pn, "n")
      } else {
        if (case != "var") args$xbar <- parse_num(input$xbar, "x̄")
        args$s2 <- opt_num(input$s2, "s²"); args$n <- parse_num(input$n, "n")
      }
      do.call(solve_mean_test, args)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Estimatorer og MLE (kap. 8) ---------------------------------------------------------------------
# Regnes først, når siden bygges: solvers_kap8_mle.R indlæses efter denne fil
mle_choices <- function() c(setNames(names(MLE_CLOSED), vapply(MLE_CLOSED, `[[`, "", "label")),
                            "Own PDF or PMF f(x; θ)" = "custom", "PMF given as a table in θ" = "table")

mod_estim_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The problem",
        radioButtons(ns("mode"), NULL,
                     c("Bias, variance and MSE of an estimator" = "bias", "Maximum likelihood (MLE)" = "mle"))),
      conditionalPanel(cond_js(ns, "mode", "bias"),
        input_section("The sample",
          selectInput(ns("dist"), "Each Xᵢ follows",
                      c(setNames(names(ESTIM_DISTS), vapply(ESTIM_DISTS, `[[`, "", "label")), "Own PDF f(x; θ)" = "custom")),
          conditionalPanel(cond_js(ns, "dist", "binomial"), num_input(ns("m"), "m (known)", "3")),
          conditionalPanel(cond_js(ns, "dist", "unif_ab"),
            layout_columns(col_widths = c(6, 6), textInput(ns("ua"), "a =", "0"), textInput(ns("ub"), "b =", "sqrt(theta)")),
            tags$p(class = "input-hint", "a and b may contain theta, e.g. a = 0 and b = sqrt(theta).")),
          conditionalPanel(cond_js(ns, "dist", "custom"),
            textInput(ns("ef"), "f(x; theta) =", "2*x/theta^2"),
            layout_columns(col_widths = c(6, 6), textInput(ns("elo"), "for x from", "0"), textInput(ns("ehi"), "to", "theta")),
            num_input(ns("eth"), "Value of θ (optional)", "", placeholder = "e.g. 1/2"),
            tags$p(class = "input-hint",
                   "The limits may contain theta. The page finds E[X₁] and Var(X₁) as formulas in θ. Write the estimator with xbar or x1 + ... + xn, and n as a letter or a number.")),
          num_input(ns("n"), "Number of observations n (number or n)", "4"),
          textInput(ns("e1"), "Estimator 1", "xbar"),
          uiOutput(ns("read1")),
          # Klikbare eksempler: et klik skriver eksemplet i feltet (input$e1_ex)
          tags$div(class = "estim-examples", tags$span(class = "input-hint", "Examples:"),
            lapply(c("xbar", "(x1 + ... + xn)/n", "mean(x^2)", "s2", "3/2*xbar"), function(k) tags$button(
              type = "button", class = "btn btn-sm btn-outline-primary", k,
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});", ns("e1_ex"), k)))),
          textInput(ns("e2"), "Estimator 2 (optional, for comparison)", "(x1 + 2*x2 + 3*x3 + 4*x4)/10"),
          uiOutput(ns("read2")),
          textInput(ns("target"), "Parameter to estimate (optional)", "", placeholder = "e.g. mu^2 or lambda"),
          tags$p(class = "input-hint", "Write the estimator as in the problem:"),
          tags$dl(class = "estim-words input-hint",
            lapply(list(c("x1, x2, …", "single observations, e.g. (x1 + 2*x2)/3"),
                        c("x1 + ... + xn", "the sum of all observations, e.g. (x1 + ... + x600)/1800"),
                        c("xbar", "the sample mean"), c("s2", "the sample variance, e.g. xbar^2 - s2/n"),
                        c("mean(x^2)", "the mean of a function (Uniform, Exponential and own PDF)")),
                   function(r) tagList(tags$dt(tags$code(r[1])), tags$dd(r[2])))),
          tags$p(class = "input-hint", "S is short for the sum x1 + ... + xn. Parameter names: lambda, p, mu, sigma, theta."))),
      conditionalPanel(cond_js(ns, "mode", "mle"),
        input_section("Model and data",
          selectInput(ns("model"), "Each Xᵢ follows", mle_choices(), selected = "custom"),
          conditionalPanel(cond_js(ns, "model", "custom"),
            textInput(ns("f"), "f(x; theta) =", "(theta + 1)*x^theta"),
            layout_columns(col_widths = c(6, 6), num_input(ns("tlo"), "θ from", "-0.99"),
                           num_input(ns("thi"), "θ to", "50")),
            tags$p(class = "input-hint",
                   "Write the parameter as theta. θ from and to is the search interval for the maximum. Leave the observations empty to get the method for a general n (L, ℓ, ℓ′ = 0, θ̂ and ℓ″).")),
          conditionalPanel(cond_js(ns, "model", "binomial"), num_input(ns("mm"), "m (known)", "3")),
          conditionalPanel(cond_js(ns, "model", "table"),
            textInput(ns("tvals"), "Values of x", "1, 2, 3"),
            textInput(ns("tpmf"), "P(X = x) for each value, separated by ;", "theta/4; theta/2; 1 - 3*theta/4"),
            textAreaInput(ns("tx"), "Observations", "2 3 1 3", rows = 2, resize = "vertical"),
            layout_columns(col_widths = c(6, 6), num_input(ns("plo"), "Parameter from", "0"), num_input(ns("phi"), "to", "1")),
            num_input(ns("tmean"), "Find the parameter so that E[X] = (optional)", "", placeholder = "e.g. 0"),
            tags$p(class = "input-hint",
                   "The parameter may be called theta, p or another letter. The probabilities are in the same order as the values.")),
          conditionalPanel(cond_js(ns, "model", "table", negate = TRUE),
            textAreaInput(ns("x"), "Observations", "0.91", rows = 2, resize = "vertical"),
            tags$p(class = "input-hint",
                   "If only n and x̄ are known (e.g. Bernoulli with x̄ = 0.54), leave the observations empty and fill in the fields below."),
            layout_columns(col_widths = c(6, 6), num_input(ns("mn"), "n", "", placeholder = "e.g. 1000"),
                           num_input(ns("mx"), "x̄", "", placeholder = "e.g. 0.54"))))),
      input_hint),
    note_ids = c("estimator", "mle"),
    intro = "For problems such as \"find the bias and MSE of the estimator\", \"which of the two estimators is best?\" and \"find the maximum likelihood estimate\"."
  )
}

mod_estim_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Egen tæthed: eksemplet er Vinter 2018/19 Opg 6, hvor estimatoren står med xbar og n er et bogstav
    observeEvent(input$dist, {
      if (identical(input$dist, "custom")) {
        updateTextInput(session, "n", value = "n")
        updateTextInput(session, "e1", value = "3/2*xbar")
        updateTextInput(session, "e2", value = "")
      }
    }, ignoreInit = TRUE)
    observeEvent(input$e1_ex, updateTextInput(session, "e1", value = input$e1_ex))
    # "Read as": estimatoren som formel, så man kan se, at den er læst som i opgaven
    read_as <- function(id) renderUI({
      t <- estim_read_tex(input[[id]], trimws(input$n %||% "n"), input$dist %||% "")
      if (!is.null(t)) tags$p(class = "input-hint estim-read", sprintf("Read as: \\(\\displaystyle %s\\)", t))
    })
    output$read1 <- read_as("e1")
    output$read2 <- read_as("e2")
    res <- reactive(safe_solve({
      if (identical(input$mode, "bias") && identical(input$dist, "custom")) {
        solve_estimator_density(input$ef, input$elo, input$ehi, trimws(input$n %||% "n"), input$e1, input$e2 %||% "",
                                theta0 = opt_num(input$eth, "θ"))
      } else if (identical(input$mode, "bias")) {
        nn <- trimws(input$n %||% ""); nn <- if (grepl("^[A-Za-z]", nn)) nn else parse_int(nn, "n", 1)
        solve_estimator(input$dist, nn, input$e1, input$e2 %||% "",
                        m = if (input$dist == "binomial") parse_num(input$m, "m") else NA,
                        target = input$target %||% "", a = input$ua %||% "0", b = input$ub %||% "theta")
      } else if (identical(input$model, "table")) {
        solve_mle_table(input$tvals, input$tpmf, opt_vec(input$tx, "The observations"),
                        th_lo = parse_num(input$plo, "Parameter from"), th_hi = parse_num(input$phi, "Parameter to"),
                        mean_target = opt_num(input$tmean, "E[X]"))
      } else {
        x <- opt_vec(input$x, "The observations")
        solve_mle(input$model, x = x, n = opt_num(input$mn, "n"), xbar = opt_num(input$mx, "x̄"),
                  m = if (input$model == "binomial") parse_num(input$mm, "m") else NA,
                  f_expr = input$f %||% "", th_lo = opt_num(input$tlo, "θ from"), th_hi = opt_num(input$thi, "θ to"))
      }
    })) |> debounce(500)
    bind_result(output, res)
  })
}

# Pivot og konfidensinterval for θ (kap. 8) ------------------------------------------------------
mod_pivot_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Model",
        selectInput(ns("model"), "Each Xᵢ follows",
                    setNames(names(PIVOT_MODELS), vapply(PIVOT_MODELS, `[[`, "", "label"))),
        conditionalPanel(cond_js(ns, "model", "exp", negate = TRUE),
          layout_columns(col_widths = c(6, 6), num_input(ns("a"), "a in aθ", "4"),
            conditionalPanel(cond_js(ns, "model", "norm_scale"), num_input(ns("b"), "b in bθ²", "1")),
            conditionalPanel(cond_js(ns, "model", "norm_loc"), num_input(ns("sigma2"), "σ²", "4")))),
        tags$p(class = "input-hint", "E.g. Xᵢ ~ N(4θ, θ²): a = 4 and b = 1. Exponential(θ) uses θ as the rate.")),
      input_section("Data",
        radioButtons(ns("dmode"), NULL,
                     c("The observations" = "data", "x̄ and n are given" = "sum", "Only n (the formula)" = "n"), inline = TRUE),
        conditionalPanel(cond_js(ns, "dmode", "data"),
          textAreaInput(ns("x"), "Observations", "3.20 3.53 2.8 3.36 2.37 3.11 3.76 2.31 2.97", rows = 3,
                        resize = "vertical")),
        conditionalPanel(cond_js(ns, "dmode", "data", negate = TRUE),
          layout_columns(col_widths = c(6, 6),
            conditionalPanel(cond_js(ns, "dmode", "sum"), num_input(ns("xbar"), "x̄", "3.04556")),
            num_input(ns("n"), "n", "9")))),
      input_section("Interval and test",
        layout_columns(col_widths = c(6, 6), num_input(ns("conf"), "Confidence level", "0.95"),
                       num_input(ns("theta0"), "H₀: θ₀ = (optional)", "1")),
        tags$p(class = "input-hint",
               "With θ₀, H₀: θ = θ₀ is tested against θ ≠ θ₀ at level α = 1 − the confidence level. Leave the field empty for the interval only.")),
      input_hint),
    note_ids = c("pivot", "konfidensinterval"), plot = FALSE,
    intro = "For problems such as \"find the distribution of \\(Q\\), explain why \\(Q\\) is a pivot, and show that … is a 95 % confidence interval for \\(\\theta\\)\". Follows the pivotal method: find \\(Q\\), find an interval for \\(Q\\), and isolate \\(\\theta\\)."
  )
}

mod_pivot_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      model <- input$model
      args <- list(model = model, conf = parse_prob(input$conf, "The confidence level"),
                   theta0 = opt_num(input$theta0, "θ₀"))
      if (model != "exp") args$a <- parse_num(input$a, "a")
      if (model == "norm_scale") args$b <- parse_num(input$b, "b")
      if (model == "norm_loc") args$sigma2 <- parse_num(input$sigma2, "σ²")
      if (identical(input$dmode, "data")) {
        args$x <- parse_vec(input$x, "The observations")
      } else {
        args$n <- parse_int(input$n, "n", 1)
        if (identical(input$dmode, "sum")) args$xbar <- parse_num(input$xbar, "x̄") else args$theta0 <- NA
      }
      do.call(solve_pivot, args)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Simpel lineær regression (kap. 8.5) -------------------------------------------------------------
mod_regr_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Data",
        radioButtons(ns("dmode"), NULL, c("Par (x, y)" = "par", "Two lists" = "lister"), inline = TRUE),
        conditionalPanel(cond_js(ns, "dmode", "par"),
          textAreaInput(ns("pairs"), "Datapar (x, y)", "(1, 3) (2, 4) (3, 8) (4, 9)", rows = 3, resize = "vertical"),
          tags$p(class = "input-hint",
                 "One pair per bracket, as in the problem. With a decimal comma write ; between the numbers: (1,1; 4,5).")),
        conditionalPanel(cond_js(ns, "dmode", "lister"),
          textInput(ns("xs"), "x values", "1, 2, 3, 4"),
          textInput(ns("ys"), "y values", "3, 4, 8, 9")),
        num_input(ns("sigma2"), "Error variance: εᵢ ~ N(0, σ²) (optional)", "", placeholder = "e.g. 40"),
        tags$p(class = "input-hint", "N(0, 40) means σ² = 40. Do not square it. Empty: the variance and MSE are given with σ².")),
      input_section("Questions",
        question_rows_ui(ns, REGR_QUESTIONS, defaults = list(list(type = "pred", a = "2.5")),
          hint = "The estimates of the intercept and the slope and the regression line are always given. Add only what the problem asks.")),
      input_hint),
    note_ids = c("regression", "regression-estimator", "saetning-d", "r2"),
    intro = "For problems with data pairs \\((x_i, y_i)\\) and the model \\(Y_i = \\beta_0 + \\beta_1 x_i + \\varepsilon_i\\): the estimates \\(\\hat\\beta_0\\) and \\(\\hat\\beta_1\\) (least squares = maximum likelihood), the prediction \\(\\hat y\\) for a given \\(x\\), the distribution, bias and MSE of \\(\\hat\\beta_1\\), the probability that \\(\\hat\\beta_1\\) misses \\(\\beta_1\\) by more than \\(d\\) and the coefficient of determination \\(r^2\\)."
  )
}

mod_regr_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, REGR_QUESTIONS, n_default = 1)
    res <- reactive(safe_solve({
      d <- if (identical(input$dmode, "lister")) {
        list(x = parse_vec(input$xs, "the x values"), y = parse_vec(input$ys, "the y values"))
      } else parse_pairs(input$pairs)
      solve_regression(d$x, d$y, qs(), sigma2 = input$sigma2 %||% "")
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Test med kritisk værdi og styrke (kap. 8.4) ------------------------------------------------------
mod_crit_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The test statistic",
        selectInput(ns("family"), "Distribution", setNames(names(CRIT_FAMILIES), vapply(CRIT_FAMILIES, `[[`, "", "label")),
                    selected = "chisq"),
        conditionalPanel(cond_js(ns, "family", "custom", negate = TRUE),
          layout_columns(col_widths = c(6, 6),
            num_input(ns("p0"), "Under H₀", "1"),
            num_input(ns("p1"), "Under H₁", "7", placeholder = "empty: no power")),
          tags$p(class = "input-hint",
                 "The value of the parameter under each hypothesis: μ for Normal, λ for Exponential and the degrees of freedom for χ². Leave H₁ empty when H₁ is not a single value (e.g. λ < 2). Then the power is not computed.")),
        conditionalPanel(cond_js(ns, "family", "normal"),
          layout_columns(col_widths = c(6, 6),
            num_input(ns("sigma2"), "Known variance σ²", "1"),
            num_input(ns("n"), "Number n", "", placeholder = "empty: n as a letter")),
          tags$p(class = "input-hint", "One observation: n = 1. With more observations the test statistic is the sample mean X̄.")),
        conditionalPanel(cond_js(ns, "family", "custom"),
          textInput(ns("f0"), "PDF under H₀: f(x) =", "2*x"),
          textInput(ns("f1"), "PDF under H₁: f(x) =", "3*x^2", placeholder = "empty: no power"),
          layout_columns(col_widths = c(6, 6), num_input(ns("lo"), "for x from", "0"), num_input(ns("hi"), "to", "1")))),
      input_section("The test",
        radioButtons(ns("accept"), NULL, c("Accept H₀ if X ≤ c" = "le", "Accept H₀ if X ≥ c" = "ge")),
        radioButtons(ns("given"), NULL, c("α is given" = "alpha", "c is given" = "crit"), inline = TRUE),
        conditionalPanel(cond_js(ns, "given", "alpha"), num_input(ns("alpha"), "Significance level α", "0.06")),
        conditionalPanel(cond_js(ns, "given", "crit"), num_input(ns("crit"), "Critical value c", "3.5")),
        textInput(ns("obs"), "Observed value (optional)", "3.74", placeholder = "e.g. 2.3"),
        tags$p(class = "input-hint", "Normal: write the sample mean x̄, or all the observations separated by spaces.")),
      input_hint),
    note_ids = c("kritisk-vaerdi", "hypotesetest"),
    intro = "For problems such as \"accept \\(H_0\\) if \\(X \\le c\\): find \\(c\\) so that the test has significance level \\(\\alpha\\), and compute the power\". The test statistic is one observation or a sample mean, and its distribution is known under \\(H_0\\) and \\(H_1\\)."
  )
}

mod_crit_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Ét tal må have decimalkomma (3,74). Flere observationer adskilles med mellemrum eller ;
    read_obs <- function(txt) {
      txt <- trimws(txt %||% "")
      if (!nzchar(txt)) return(NULL)
      if (grepl("[[:space:];]", txt)) parse_vec(txt, "The observations") else parse_num(txt, "The observed value")
    }
    res <- reactive(safe_solve({
      fam <- input$family
      by_alpha <- identical(input$given, "alpha")
      args <- list(family = fam, accept = input$accept,
                   alpha = if (by_alpha) parse_prob(input$alpha, "The significance level α") else NA,
                   crit = if (by_alpha) NA else parse_num(input$crit, "c"),
                   obs = read_obs(input$obs))
      if (fam == "custom") {
        args <- c(args, list(f0 = input$f0, f1 = input$f1, lo = parse_num(input$lo, "Lower limit"),
                             hi = parse_num(input$hi, "Upper limit")))
      } else {
        args <- c(args, list(p0 = parse_num(input$p0, "The parameter under H₀"), p1 = opt_num(input$p1, "The parameter under H₁")))
      }
      if (fam == "normal") args <- c(args, list(sigma2 = opt_num(input$sigma2, "σ²"), n = opt_num(input$n, "n")))
      do.call(solve_crit_test, args)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

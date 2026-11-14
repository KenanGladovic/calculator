# Kapitel 6–8: min og maks og summer, normalapproksimation, konfidensinterval og test, estimatorer og MLE, regression, test med kritisk værdi

# Min, maks og summer (kap. 6) ----------------------------------------------------------------
mod_minmax_ui <- function(id) {
  ns <- NS(id)
  fam_ch <- setNames(names(MINMAX_FAMILIES), vapply(MINMAX_FAMILIES, `[[`, "", "label"))
  sum_ch <- setNames(names(SUM_FAMILIES), vapply(SUM_FAMILIES, `[[`, "", "label"))
  calc_page(ns,
    tagList(
      input_section("Opgaven",
        radioButtons(ns("mode"), NULL,
                     c("Min eller maks af uafhængige variable" = "minmax", "Sum af uafhængige variable" = "sum",
                                         "Tilfældig sum Σ Yᵢ (tilfældigt antal led)" = "random")),
        conditionalPanel(cond_js(ns, "mode", "minmax"),
          radioButtons(ns("op"), "Y =", c("min{X₁, …, Xₙ}" = "min", "max{X₁, …, Xₙ}" = "max"), inline = TRUE),
          selectInput(ns("fam"), "Hver Xᵢ følger", fam_ch, selected = "exponential"),
          textInput(ns("pars"), "Parameter for hver variabel", "lambda1, lambda2"),
          textInput(ns("n"), "Eller n ens variable: n =", "", placeholder = "tom: én variabel pr. parameter"),
          tags$p(class = "input-hint",
                 "Parametre må være tal eller navne (lambda1, p, q), så svaret står med bogstaver. Ved n ens variable skrives én parameter, og n må være et navn.")),
        conditionalPanel(cond_js(ns, "mode", "sum"),
          selectInput(ns("sfam"), "Hver Xᵢ følger", sum_ch, selected = "gamma"),
          textInput(ns("spars"), "Parameter for hver (eller antal n)", "1, 2"),
          conditionalPanel(cond_js(ns, "sfam", c("binomial", "bernoulli", "gamma", "exponential", "geometric")),
            textInput(ns("sextra"), "Fælles parameter (p eller λ)", "lambda")),
          conditionalPanel(cond_js(ns, "sfam", "normal"), textInput(ns("svar"), "Varians for hver", "1, 4")),
          tags$p(class = "input-hint",
                 "Poisson, Binomial, Gamma og Normal: én værdi pr. variabel. Bernoulli, Exponential og Geometric: antallet n af led.")),
        conditionalPanel(cond_js(ns, "mode", "random"),
          dist_picker_ui(ns("N"), "Antallet N følger", selected = "binomial", cont = FALSE),
          dist_picker_ui(ns("Y"), "Hvert Yᵢ følger", selected = "geometric"),
          radioButtons(ns("start"), "Summen starter i", c("i = 1 (N led)" = "1", "i = 0 (N + 1 led)" = "0"),
                       selected = "0", inline = TRUE))),
      input_hint),
    note_ids = c("saetning-a2", "saetning-b", "minmax-noter"), plot = FALSE,
    intro = "Til opgaver som \"find fordelingen af \\(Y = \\min\\{X_1, X_2\\}\\)\", summer af uafhængige variable (Sætning B) og tilfældige summer \\(\\sum_{i=0}^{X} Y_i\\). Svaret står med parametrene som bogstaver, når de er skrevet som navne."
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
      input_section("Opgaven",
        radioButtons(ns("mode"), NULL,
                     c("Sandsynlighed for en sum eller et gennemsnit" = "prob", "Mindste n, så X̄ er tæt på μ" = "n"))),
      conditionalPanel(cond_js(ns, "mode", "prob"),
        input_section("Summen",
          dist_picker_ui(ns("X"), "Hver Xᵢ følger", selected = "poisson"),
          layout_columns(col_widths = c(6, 6), num_input(ns("nn"), "Antal led n", "1"),
                         selectInput(ns("what"), "Hændelsen gælder",
                                     c("summen S" = "sum", "gennemsnittet X̄" = "mean"))),
          interval_row_ui(ns, "490", "510", var = "S"),
          tags$p(class = "input-hint",
                 "Tom grænse betyder ±∞. Én Poisson(500) er det samme som en sum af 500 Poisson(1), så n = 1 er fint."))),
      conditionalPanel(cond_js(ns, "mode", "n"),
        input_section("Krav",
          layout_columns(col_widths = c(6, 6), num_input(ns("s2"), "Var(Xᵢ) = σ²", "1"),
                         num_input(ns("eps"), "Højst ε fra μ", "0.4")),
          num_input(ns("conf"), "Med sikkerhed", "0.95"),
          checkboxInput(ns("normal"), "Xᵢ er normalfordelte (ellers CLT)", TRUE))),
      input_hint),
    note_ids = c("clt", "saetning-c"),
    intro = "Til opgaver, hvor en sum eller et gennemsnit af mange uafhængige variable approksimeres med en normalfordeling, fx \\(P(490 \\le X \\le 510)\\) for \\(X \\sim \\text{Poisson}(500)\\). Viser den eksakte værdi og approksimationen med og uden kontinuitetskorrektion."
  )
}

mod_clt_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "500"), selected = "poisson")
    res <- reactive(safe_solve({
      if (identical(input$mode, "n")) {
        solve_min_n_mean(parse_num(input$s2, "σ²"), parse_num(input$eps, "ε"), parse_prob(input$conf, "Sikkerheden"),
                         isTRUE(input$normal))
      } else {
        x <- X()
        if (x$kind != "dist") stop("Vælg en standardfordeling.", call. = FALSE)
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
        radioButtons(ns("dmode"), NULL, c("Observationerne" = "data", "x̄, s² og n er givet" = "sum"), inline = TRUE),
        conditionalPanel(cond_js(ns, "dmode", "data"),
          textAreaInput(ns("x"), "Observationer", "3.93 3.41 3.08 4.72 3.37 4.03 4.82", rows = 3, resize = "vertical")),
        conditionalPanel(cond_js(ns, "dmode", "sum"),
          conditionalPanel(cond_js(ns, "case", "prop", negate = TRUE),
            layout_columns(col_widths = c(4, 4, 4),
              conditionalPanel(cond_js(ns, "case", "var", negate = TRUE), num_input(ns("xbar"), "x̄", "8.26")),
              num_input(ns("s2"), "s²", "4.43"), num_input(ns("n"), "n", "200")),
            tags$p(class = "input-hint", "Er standardafvigelsen s givet, så skriv s² som fx 17^2.")),
          conditionalPanel(cond_js(ns, "case", "prop"),
            layout_columns(col_widths = c(6, 6), num_input(ns("k"), "Antal succeser k", "515"),
                           num_input(ns("pn"), "Antal forsøg n", "1000")))),
        conditionalPanel(cond_js(ns, "case", "z"), num_input(ns("sigma2"), "Kendt varians σ²", "1"))),
      input_section("Test og interval",
        conditionalPanel(cond_js(ns, "case", "var", negate = TRUE),
          layout_columns(col_widths = c(6, 6), num_input(ns("mu0"), "H₀: μ₀ (eller p₀) =", "4"),
                         selectInput(ns("alt"), "H₁",
                                     c("≠ (tosidet)" = "ne", "> (ensidet)" = "gt", "< (ensidet)" = "lt"),
                                     selectize = FALSE))),
        layout_columns(col_widths = c(6, 6),
          conditionalPanel(cond_js(ns, "case", "var", negate = TRUE),
                           num_input(ns("alpha"), "Signifikansniveau α", "0.05")),
          num_input(ns("conf"), "Konfidensniveau", "0.95")),
        tags$p(class = "input-hint",
               "Lad μ₀ stå tom for kun at få konfidensintervallet. For σ² gives kun intervallet.")),
      input_hint),
    note_ids = c("konfidensinterval", "hypotesetest", "p-vaerdi"), plot = FALSE,
    intro = "Til opgaver som \"opstil en statistisk model og test \\(H_0: \\mu = \\mu_0\\)\" og \"find et 95 %-konfidensinterval\" for \\(\\mu\\), \\(p\\) eller \\(\\sigma^2\\). Giver modellen, teststørrelsen, acceptområdet, p-værdien og intervallet, med forklaringer i ord."
  )
}

mod_ttest_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      case <- input$case
      mu0 <- if (case == "var") NA else opt_num(input$mu0, "μ₀")
      args <- list(case = case, mu0 = mu0, alt = input$alt, alpha = parse_prob(input$alpha, "α"),
                   conf = parse_prob(input$conf, "Konfidensniveauet"),
                   sigma2 = if (case == "z") parse_num(input$sigma2, "σ²") else NA)
      if (identical(input$dmode, "data")) {
        args$x <- parse_vec(input$x, "Observationerne")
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
                            "Egen tæthed eller PMF f(x; θ)" = "custom", "PMF givet som tabel i θ" = "table")

mod_estim_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Opgaven",
        radioButtons(ns("mode"), NULL,
                     c("Bias, varians og MSE af en estimator" = "bias", "Maksimum likelihood (MLE)" = "mle"))),
      conditionalPanel(cond_js(ns, "mode", "bias"),
        input_section("Stikprøven",
          selectInput(ns("dist"), "Hver Xᵢ følger",
                      c(setNames(names(ESTIM_DISTS), vapply(ESTIM_DISTS, `[[`, "", "label")), "Egen tæthed f(x; θ)" = "custom")),
          conditionalPanel(cond_js(ns, "dist", "binomial"), num_input(ns("m"), "m (kendt)", "3")),
          conditionalPanel(cond_js(ns, "dist", "custom"),
            textInput(ns("ef"), "f(x; theta) =", "2*x/theta^2"),
            layout_columns(col_widths = c(6, 6), textInput(ns("elo"), "for x fra", "0"), textInput(ns("ehi"), "til", "theta")),
            num_input(ns("eth"), "Værdi af θ (valgfri)", "", placeholder = "fx 1/2"),
            tags$p(class = "input-hint",
                   "Grænserne må indeholde theta. Siden finder E[X₁] og Var(X₁) som formler i θ. Skriv estimatoren med xbar eller S, og n som bogstav eller tal.")),
          num_input(ns("n"), "Antal observationer n (tal eller n)", "4"),
          textInput(ns("e1"), "Estimator 1", "xbar"),
          textInput(ns("e2"), "Estimator 2 (valgfri, til sammenligning)", "(x1 + 2*x2 + 3*x3 + 4*x4)/10"),
          textInput(ns("target"), "Parameter der estimeres (valgfri)", "", placeholder = "fx mu^2 eller lambda"),
          tags$p(class = "input-hint",
                 "Skriv i x1, …, xn, S (summen) eller xbar (= S/n). Med n som bogstav: brug xbar, S, xbar^2 og s2 (stikprøvevariansen), fx xbar^2 - s2/n. Parameternavne: lambda, p, mu, sigma, theta."))),
      conditionalPanel(cond_js(ns, "mode", "mle"),
        input_section("Model og data",
          selectInput(ns("model"), "Hver Xᵢ følger", mle_choices(), selected = "custom"),
          conditionalPanel(cond_js(ns, "model", "custom"),
            textInput(ns("f"), "f(x; theta) =", "(theta + 1)*x^theta"),
            layout_columns(col_widths = c(6, 6), num_input(ns("tlo"), "θ fra", "-0.99"),
                           num_input(ns("thi"), "θ til", "50")),
            tags$p(class = "input-hint",
                   "Skriv parameteren som theta. θ fra og til er søgeintervallet for maksimum. Lad observationerne stå tomme for at få fremgangsmåden for et generelt n (L, ℓ, ℓ′ = 0, θ̂ og ℓ″).")),
          conditionalPanel(cond_js(ns, "model", "binomial"), num_input(ns("mm"), "m (kendt)", "3")),
          conditionalPanel(cond_js(ns, "model", "table"),
            textInput(ns("tvals"), "Værdier af x", "1, 2, 3"),
            textInput(ns("tpmf"), "P(X = x) for hver værdi, adskilt med ;", "theta/4; theta/2; 1 - 3*theta/4"),
            textAreaInput(ns("tx"), "Observationer", "2 3 1 3", rows = 2, resize = "vertical"),
            layout_columns(col_widths = c(6, 6), num_input(ns("plo"), "Parameter fra", "0"), num_input(ns("phi"), "til", "1")),
            num_input(ns("tmean"), "Find parameteren, så E[X] = (valgfri)", "", placeholder = "fx 0"),
            tags$p(class = "input-hint",
                   "Parameteren må hedde theta, p eller et andet bogstav. Sandsynlighederne står i samme rækkefølge som værdierne.")),
          conditionalPanel(cond_js(ns, "model", "table", negate = TRUE),
            textAreaInput(ns("x"), "Observationer", "0.91", rows = 2, resize = "vertical"),
            tags$p(class = "input-hint",
                   "Kendes kun n og x̄ (fx Bernoulli med x̄ = 0.54), så lad observationerne stå tomme og udfyld felterne nedenfor."),
            layout_columns(col_widths = c(6, 6), num_input(ns("mn"), "n", "", placeholder = "fx 1000"),
                           num_input(ns("mx"), "x̄", "", placeholder = "fx 0.54"))))),
      input_hint),
    note_ids = c("estimator", "mle"),
    intro = "Til opgaver som \"bestem bias og MSE for estimatoren\", \"hvilken af de to estimatorer er bedst?\" og \"find maksimum likelihood-estimatet\"."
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
    res <- reactive(safe_solve({
      if (identical(input$mode, "bias") && identical(input$dist, "custom")) {
        solve_estimator_density(input$ef, input$elo, input$ehi, trimws(input$n %||% "n"), input$e1, input$e2 %||% "",
                                theta0 = opt_num(input$eth, "θ"))
      } else if (identical(input$mode, "bias")) {
        nn <- trimws(input$n %||% ""); nn <- if (grepl("^[A-Za-z]", nn)) nn else parse_int(nn, "n", 1)
        solve_estimator(input$dist, nn, input$e1, input$e2 %||% "",
                        m = if (input$dist == "binomial") parse_num(input$m, "m") else NA,
                        target = input$target %||% "")
      } else if (identical(input$model, "table")) {
        solve_mle_table(input$tvals, input$tpmf, opt_vec(input$tx, "Observationerne"),
                        th_lo = parse_num(input$plo, "Parameter fra"), th_hi = parse_num(input$phi, "Parameter til"),
                        mean_target = opt_num(input$tmean, "E[X]"))
      } else {
        x <- opt_vec(input$x, "Observationerne")
        solve_mle(input$model, x = x, n = opt_num(input$mn, "n"), xbar = opt_num(input$mx, "x̄"),
                  m = if (input$model == "binomial") parse_num(input$mm, "m") else NA,
                  f_expr = input$f %||% "", th_lo = opt_num(input$tlo, "θ fra"), th_hi = opt_num(input$thi, "θ til"))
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
        selectInput(ns("model"), "Hver Xᵢ følger",
                    setNames(names(PIVOT_MODELS), vapply(PIVOT_MODELS, `[[`, "", "label"))),
        conditionalPanel(cond_js(ns, "model", "exp", negate = TRUE),
          layout_columns(col_widths = c(6, 6), num_input(ns("a"), "a i aθ", "4"),
            conditionalPanel(cond_js(ns, "model", "norm_scale"), num_input(ns("b"), "b i bθ²", "1")),
            conditionalPanel(cond_js(ns, "model", "norm_loc"), num_input(ns("sigma2"), "σ²", "4")))),
        tags$p(class = "input-hint", "Fx Xᵢ ~ N(4θ, θ²): a = 4 og b = 1. Exponential(θ) bruger θ som rate.")),
      input_section("Data",
        radioButtons(ns("dmode"), NULL,
                     c("Observationerne" = "data", "x̄ og n er givet" = "sum", "Kun n (formlen)" = "n"), inline = TRUE),
        conditionalPanel(cond_js(ns, "dmode", "data"),
          textAreaInput(ns("x"), "Observationer", "3.20 3.53 2.8 3.36 2.37 3.11 3.76 2.31 2.97", rows = 3,
                        resize = "vertical")),
        conditionalPanel(cond_js(ns, "dmode", "data", negate = TRUE),
          layout_columns(col_widths = c(6, 6),
            conditionalPanel(cond_js(ns, "dmode", "sum"), num_input(ns("xbar"), "x̄", "3.04556")),
            num_input(ns("n"), "n", "9")))),
      input_section("Interval og test",
        layout_columns(col_widths = c(6, 6), num_input(ns("conf"), "Konfidensniveau", "0.95"),
                       num_input(ns("theta0"), "H₀: θ₀ = (valgfri)", "1")),
        tags$p(class = "input-hint",
               "Med θ₀ testes H₀: θ = θ₀ mod θ ≠ θ₀ på niveau α = 1 − konfidensniveauet. Lad feltet stå tomt for kun intervallet.")),
      input_hint),
    note_ids = c("pivot", "konfidensinterval"), plot = FALSE,
    intro = "Til opgaver som \"find fordelingen af \\(Q\\), forklar hvorfor \\(Q\\) er en pivot, og vis at … er et 95 %-konfidensinterval for \\(\\theta\\)\". Følger pivotmetoden: find \\(Q\\), find et interval for \\(Q\\), og isolér \\(\\theta\\)."
  )
}

mod_pivot_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      model <- input$model
      args <- list(model = model, conf = parse_prob(input$conf, "Konfidensniveauet"),
                   theta0 = opt_num(input$theta0, "θ₀"))
      if (model != "exp") args$a <- parse_num(input$a, "a")
      if (model == "norm_scale") args$b <- parse_num(input$b, "b")
      if (model == "norm_loc") args$sigma2 <- parse_num(input$sigma2, "σ²")
      if (identical(input$dmode, "data")) {
        args$x <- parse_vec(input$x, "Observationerne")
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
        radioButtons(ns("dmode"), NULL, c("Par (x, y)" = "par", "To lister" = "lister"), inline = TRUE),
        conditionalPanel(cond_js(ns, "dmode", "par"),
          textAreaInput(ns("pairs"), "Datapar (x, y)", "(1, 3) (2, 4) (3, 8) (4, 9)", rows = 3, resize = "vertical"),
          tags$p(class = "input-hint",
                 "Ét par pr. parentes, som i opgaven. Med decimalkomma skrives ; mellem tallene: (1,1; 4,5).")),
        conditionalPanel(cond_js(ns, "dmode", "lister"),
          textInput(ns("xs"), "x-værdier", "1, 2, 3, 4"),
          textInput(ns("ys"), "y-værdier", "3, 4, 8, 9"))),
      input_section("Spørgsmål",
        question_rows_ui(ns, REGR_QUESTIONS, defaults = list(list(type = "pred", a = "2.5")),
          hint = "Estimaterne for afskæringen og hældningen og regressionslinjen gives altid. Tilføj kun det, opgaven spørger om.")),
      input_hint),
    note_ids = c("regression", "regression-estimator", "r2"),
    intro = "Til opgaver med datapar \\((x_i, y_i)\\) og modellen \\(Y_i = \\beta_0 + \\beta_1 x_i + \\varepsilon_i\\): estimaterne \\(\\hat\\beta_0\\) og \\(\\hat\\beta_1\\) (mindste kvadrater = maksimum likelihood), forudsigelsen \\(\\hat y\\) for et givet \\(x\\), bias og MSE for \\(\\hat\\beta_1\\) og coefficient of determination \\(r^2\\)."
  )
}

mod_regr_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, REGR_QUESTIONS, n_default = 1)
    res <- reactive(safe_solve({
      d <- if (identical(input$dmode, "lister")) {
        list(x = parse_vec(input$xs, "x-værdierne"), y = parse_vec(input$ys, "y-værdierne"))
      } else parse_pairs(input$pairs)
      solve_regression(d$x, d$y, qs())
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Test med kritisk værdi og styrke (kap. 8.4) ------------------------------------------------------
mod_crit_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Teststørrelsen",
        selectInput(ns("family"), "Fordeling", setNames(names(CRIT_FAMILIES), vapply(CRIT_FAMILIES, `[[`, "", "label")),
                    selected = "chisq"),
        conditionalPanel(cond_js(ns, "family", "custom", negate = TRUE),
          layout_columns(col_widths = c(6, 6),
            num_input(ns("p0"), "Under H₀", "1"),
            num_input(ns("p1"), "Under H₁", "7", placeholder = "tom: ingen styrke")),
          tags$p(class = "input-hint",
                 "Parameterens værdi under hver hypotese: μ for Normal, λ for Exponential og antal frihedsgrader for χ². Lad H₁ stå tom, når H₁ ikke er én værdi (fx λ < 2). Så regnes styrken ikke.")),
        conditionalPanel(cond_js(ns, "family", "normal"),
          layout_columns(col_widths = c(6, 6),
            num_input(ns("sigma2"), "Kendt varians σ²", "1"),
            num_input(ns("n"), "Antal n", "", placeholder = "tom: n som bogstav")),
          tags$p(class = "input-hint", "Én observation: n = 1. Med flere observationer er teststørrelsen gennemsnittet X̄.")),
        conditionalPanel(cond_js(ns, "family", "custom"),
          textInput(ns("f0"), "Tæthed under H₀: f(x) =", "2*x"),
          textInput(ns("f1"), "Tæthed under H₁: f(x) =", "3*x^2", placeholder = "tom: ingen styrke"),
          layout_columns(col_widths = c(6, 6), num_input(ns("lo"), "for x fra", "0"), num_input(ns("hi"), "til", "1")))),
      input_section("Testet",
        radioButtons(ns("accept"), NULL, c("Accepter H₀, hvis X ≤ c" = "le", "Accepter H₀, hvis X ≥ c" = "ge")),
        radioButtons(ns("given"), NULL, c("α er givet" = "alpha", "c er givet" = "crit"), inline = TRUE),
        conditionalPanel(cond_js(ns, "given", "alpha"), num_input(ns("alpha"), "Signifikansniveau α", "0.06")),
        conditionalPanel(cond_js(ns, "given", "crit"), num_input(ns("crit"), "Kritisk værdi c", "3.5")),
        textInput(ns("obs"), "Observeret værdi (valgfri)", "3.74", placeholder = "fx 2.3"),
        tags$p(class = "input-hint", "Normal: skriv gennemsnittet x̄, eller alle observationerne adskilt med mellemrum.")),
      input_hint),
    note_ids = c("kritisk-vaerdi", "hypotesetest"),
    intro = "Til opgaver som \"accepter \\(H_0\\), hvis \\(X \\le c\\): bestem \\(c\\), så testet har signifikansniveau \\(\\alpha\\), og udregn styrken\". Teststørrelsen er én observation eller et gennemsnit, og dens fordeling er kendt under \\(H_0\\) og \\(H_1\\)."
  )
}

mod_crit_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Ét tal må have decimalkomma (3,74). Flere observationer adskilles med mellemrum eller ;
    read_obs <- function(txt) {
      txt <- trimws(txt %||% "")
      if (!nzchar(txt)) return(NULL)
      if (grepl("[[:space:];]", txt)) parse_vec(txt, "Observationerne") else parse_num(txt, "Den observerede værdi")
    }
    res <- reactive(safe_solve({
      fam <- input$family
      by_alpha <- identical(input$given, "alpha")
      args <- list(family = fam, accept = input$accept,
                   alpha = if (by_alpha) parse_prob(input$alpha, "Signifikansniveauet α") else NA,
                   crit = if (by_alpha) NA else parse_num(input$crit, "c"),
                   obs = read_obs(input$obs))
      if (fam == "custom") {
        args <- c(args, list(f0 = input$f0, f1 = input$f1, lo = parse_num(input$lo, "Nedre grænse"),
                             hi = parse_num(input$hi, "Øvre grænse")))
      } else {
        args <- c(args, list(p0 = parse_num(input$p0, "Parameteren under H₀"), p1 = opt_num(input$p1, "Parameteren under H₁")))
      }
      if (fam == "normal") args <- c(args, list(sigma2 = opt_num(input$sigma2, "σ²"), n = opt_num(input$n, "n")))
      do.call(solve_crit_test, args)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

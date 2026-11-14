# Kapitel 3 og 4: moduler --------------------------------------------------------

# Forklaringer i almindeligt sprog af fordelingen og af det valgte "Beregn" ------------------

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
  if (isTRUE(R_FUNS[[dist]]$star)) " Husk: R tæller antal fiaskoer, [IPSR] tæller antal forsøg." else ""
}

disc_query_help <- function(query, x, a, b, dist = "binomial", q = "", a_strict = FALSE, b_strict = FALSE) {
  if (query == "between") {
    A <- help_num(a, "a"); B <- help_num(b, "b")
    lo <- if (a_strict) help_num(a, "a", 1) else A          # mindste heltal med i intervallet
    hi <- if (b_strict) help_num(b, "b", -1) else B
    lo1 <- if (a_strict) A else help_num(a, "a", -1)         # tallet lige under
    return(sprintf("<b>%s %s X %s %s.</b> X tager kun heltal, så det er værdierne %s, …, %s. Beregnes som \\(F(%s) - F(%s)\\): alt til og med %s minus alt til og med %s. Tjek grænserne i opgaven: &lt; betyder, at tallet ikke er med. I R: <code>%s - %s</code>.%s",
                   A, if (a_strict) "&lt;" else "≤", if (b_strict) "&lt;" else "≤", B, lo, hi, hi, lo1, hi, lo1,
                   r_call(dist, "cdf", hi), r_call(dist, "cdf", lo1), fail_note(dist)))
  }
  if (query == "quantile") {
    return(sprintf("<b>Diskret fraktil.</b> Den mindste værdi x, hvor P(X ≤ x) når op på mindst %s. Bruges fx til \"hvor mange kast skal der til, før sandsynligheden er mindst 1/2?\". Da F springer, rammer man sjældent q præcist, så man tager første værdi over. I R: <code>%s</code>.%s",
                   help_num(q, "q"), r_call(dist, "q"), fail_note(dist)))
  }
  X <- help_num(x, "x"); Xm <- help_num(x, "x", -1); Xp <- help_num(x, "x", 1)
  A <- help_num(a, "a"); Am <- help_num(a, "a", -1); B <- help_num(b, "b")
  switch(query,
    eq = sprintf("<b>Præcis %s.</b> Sandsynligheden for, at X bliver præcis %s. Det er sandsynlighedsfunktionen (PMF) i %s, dvs. højden af én stolpe. I R: <code>%s</code>.%s",
                 X, X, X, r_call(dist, "pdf"), fail_note(dist)),
    le = sprintf("<b>Højst %s</b> (%s eller mindre). Det er fordelingsfunktionen (CDF) i %s: \\(F(%s) = P(X \\le %s)\\), summen af alle stolper til og med %s. I R: <code>%s</code>.%s",
                 X, X, X, X, X, X, r_call(dist, "cdf"), fail_note(dist)),
    lt = sprintf("<b>Mindre end %s</b> (%s tæller ikke med). X tager kun heltal, så det er det samme som højst %s, altså \\(F(%s)\\). Forskellen til \\(P(X \\le %s)\\) er netop \\(P(X = %s)\\).",
                 X, X, Xm, Xm, X, X),
    ge = sprintf("<b>Mindst %s</b> (%s eller mere). Beregnes med komplementet: alt minus det, der er højst %s, altså \\(1 - F(%s)\\).",
                 X, X, Xm, Xm),
    gt = sprintf("<b>Mere end %s</b> (%s tæller ikke med), dvs. mindst %s. Beregnes som \\(1 - F(%s)\\).", X, X, Xp, X),
    between = sprintf("<b>Fra %s til og med %s.</b> Summen af stolperne %s, …, %s. Beregnes som \\(F(%s) - F(%s)\\): alt til og med %s minus alt til og med %s.",
                      A, B, A, B, B, Am, B, Am)
  )
}

cont_query_help <- function(query, x, a, b, q, s, t, dist = "normal") {
  X <- help_num(x, "x"); A <- help_num(a, "a"); B <- help_num(b, "b"); Q <- help_num(q, "q")
  S <- help_num(s, "s"); Tt <- help_num(t, "t")
  ST <- tryCatch(fmt_txt(parse_num(s, "s") + parse_num(t, "t")), error = function(e) "s + t")
  sd_note <- if (dist == "normal") " R vil have spredningen σ, ikke variansen σ²." else ""
  switch(query,
    le = sprintf("<b>Højst %s.</b> Arealet under tætheden til venstre for %s. Det er fordelingsfunktionen (CDF) \\(F(%s)\\). For kontinuerte variable er \\(P(X = %s) = 0\\), så \\(P(X < %s)\\) giver det samme. I R: <code>%s</code>.%s",
                 X, X, X, X, X, r_call(dist, "cdf"), sd_note),
    gt = sprintf("<b>Mere end %s.</b> Arealet til højre for %s, altså \\(1 - F(%s)\\). I R: <code>1 - %s</code>.%s", X,
                 X, X, r_call(dist, "cdf"), sd_note),
    between = sprintf("<b>Mellem %s og %s.</b> Arealet under tætheden mellem de to grænser: \\(F(%s) - F(%s)\\). Om grænserne er med eller ej, er ligegyldigt for kontinuerte variable.",
                      A, B, B, A),
    quantile = sprintf("<b>Fraktil, den omvendte vej.</b> Her kender man sandsynligheden og søger x: den værdi, hvor en andel %s af fordelingen ligger under. Fx er q = 0.5 medianen, og q = 0.975 er den værdi, som kun 2,5 %% ligger over. I R: <code>%s</code>.%s",
                       Q, r_call(dist, "q"), sd_note),
    cond = sprintf("<b>Betinget: givet at X > %s.</b> Man ved allerede, at X er større end %s, og spørger, hvor sandsynligt det er, at X også er større end %s. Fx: en pære virker stadig til tiden %s. Hvad er chancen for, at den også virker til tiden %s, altså holder %s mere? For eksponentialfordelingen er svaret det samme som \\(P(X > %s)\\) (hukommelsesløshed).",
                   S, S, ST, S, ST, Tt, Tt)
  )
}

# Diskrete standardfordelinger ------------------------------------------------------
mod_disc_ui <- function(id) {
  ns <- NS(id)
  choices <- setNames(names(DISC_DISTS), vapply(DISC_DISTS, `[[`, "", "label"))
  calc_page(ns,
    tagList(
      selectInput(ns("dist"), "Fordeling", choices, selected = "binomial"),
      uiOutput(ns("about")),
      uiOutput(ns("params")),
      selectInput(ns("query"), "Beregn", DISC_QUERIES, selected = "ge"),
      conditionalPanel(cond_js(ns, "query", c("eq", "le", "lt", "ge", "gt")), num_input(ns("x"), "x", "3")),
      # Intervallet skrives som i opgaven: a < X ≤ b, med < eller ≤ ved hver grænse
      conditionalPanel(cond_js(ns, "query", "between"), interval_row_ui(ns, "2", "4")),
      conditionalPanel(cond_js(ns, "query", "quantile"), num_input(ns("q"), "q (sandsynlighed)", "0.5")),
      uiOutput(ns("query_help")),
      input_hint
    ),
    note_ids = c("diskrete-fordelinger", "cdf", "r-diskret"),
    intro = "Binomial, Poisson, Geometric og de andre diskrete standardfordelinger: sandsynligheder, fraktiler, middelværdi og varians. Vælg fordeling og hvad der skal beregnes."
  )
}

mod_disc_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$params <- renderUI(dist_param_inputs(session$ns, DISC_DISTS[[input$dist]]))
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
        P <- parse_params(spec, read_dist_params(input, spec))
        q <- input$query
        solve_disc(input$dist, P, q,
                   x = if (!q %in% c("between", "quantile")) parse_num(input$x, "x") else NA,
                   a = if (q == "between") parse_num(input$a, "a") else NA,
                   b = if (q == "between") parse_num(input$b, "b") else NA,
                   q = if (q == "quantile") parse_num(input$q, "q") else NA,
                   a_strict = identical(input$a_op, "lt"), b_strict = identical(input$b_op, "lt"))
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
      input_section("Fordelingen",
        radioButtons(ns("mode"), NULL,
                     c("Tabel: x og P(X = x)" = "liste", "Formel med c" = "formel", "Trappe-CDF: x og F(x)" = "cdf"),
                     selected = "liste"),
        # Hver måde har sine egne felter, så feltnavnene altid siger præcis, hvad der tastes
        conditionalPanel(cond_js(ns, "mode", "liste"),
          layout_columns(col_widths = c(5, 7),
            textInput(ns("xs_l"), "x", "-1, 0, 1"),
            textInput(ns("probs"), "P(X = x)", "0.2, 0.3, 0.5")),
          tags$p(class = "input-hint", "Skriv værdierne i samme rækkefølge i begge felter.")),
        conditionalPanel(cond_js(ns, "mode", "formel"),
          textInput(ns("xs_f"), "x", "1:4"),
          textInput(ns("p_expr"), "P(X = x) =", "c*x"),
          tags$p(class = "input-hint", "c findes, så sandsynlighederne summerer til 1. 1:4 betyder 1, 2, 3, 4.")),
        conditionalPanel(cond_js(ns, "mode", "cdf"),
          layout_columns(col_widths = c(5, 7),
            textInput(ns("xs_c"), "x (spring)", "0, 1, 2"),
            textInput(ns("Fv"), "F(x)", "0.2, 0.7, 1")),
          tags$p(class = "input-hint", "Aflæs F lige efter hvert spring. P(X = x) er springets højde."))
      ),
      input_section("Spørgsmål",
        question_rows_ui(ns, CDISC_QUESTIONS,
          hint = "E[X], Var(X) og σ gives altid. Tilføj kun det, opgaven spørger om. Skriv i x, fx x > 0, x == 1 | x == 4 eller x^2.")),
      input_hint
    ),
    note_ids = c("pmf", "cdf", "middelvaerdi", "varians", "funktion-sv", "betinget"),
    intro = "Til opgaver, hvor \\(X\\) har en given PMF, fx en tabel som \\(P(X = -1) = 0.2\\), \\(P(X = 0) = 0.3\\), \\(P(X = 1) = 0.5\\), eller \\(P(X = x) = cx\\). Giver \\(E[X]\\) og \\(\\operatorname{Var}(X)\\), og det, du tilføjer under Spørgsmål."
  )
}

CDISC_QUESTIONS <- list(
  prob = list(label = "Sandsynlighed P(A)", a = c("A:", "fx x > 0")),
  cond = list(label = "Betinget P(A | B)", a = c("A:", "fx x == 1"), b = c("givet B:", "fx x > 0")),
  eg   = list(label = "E[g(X)] og Var(g(X))", a = c("g(x) =", "fx x^2 eller x + 8")),
  dist = list(label = "Fordelingen af Y = g(X)", a = c("g(x) =", "fx abs(x)"))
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
      selectInput(ns("dist"), "Fordeling", choices, selected = "normal"),
      uiOutput(ns("about")),
      uiOutput(ns("params")),
      selectInput(ns("query"), "Beregn", CONT_QUERIES),
      conditionalPanel(cond_js(ns, "query", c("le", "gt")), num_input(ns("x"), "x", "1.5")),
      conditionalPanel(cond_js(ns, "query", "between"), interval_row_ui(ns, "-1", "1", "lt", "lt")),
      conditionalPanel(cond_js(ns, "query", "quantile"), num_input(ns("q"), "q (sandsynlighed)", "0.975")),
      conditionalPanel(cond_js(ns, "query", "cond"),
        layout_columns(col_widths = c(6, 6), num_input(ns("s"), "s", "1"), num_input(ns("t"), "t", "2"))),
      uiOutput(ns("query_help")),
      input_hint
    ),
    note_ids = c("uniform", "eksponential", "normal", "gamma", "gamma-funktion", "r-kontinuert"),
    intro = "Uniform, eksponential, normal og gamma: \\(P(X \\le x)\\), halesandsynligheder, intervaller, fraktiler og hukommelsesløshed."
  )
}

mod_cont_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$params <- renderUI(dist_param_inputs(session$ns, CONT_DISTS[[input$dist]]))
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
density_inputs <- function(ns, f = "c*x^2", lo = "0", hi = "1") {
  tagList(
    textInput(ns("f"), "Tæthed f(x) (c findes automatisk)", f),
    layout_columns(col_widths = c(6, 6),
      num_input(ns("lo"), "Fra", lo), num_input(ns("hi"), "Til", hi)),
    tags$p(class = "input-hint", "Uendelig: skriv Inf eller -Inf. Uden for intervallet er f(x) = 0.")
  )
}

params_section <- function(ns, check = TRUE) {
  input_section("Symbolske parametre", open = FALSE, hint = "λ, α, θ …",
    textInput(ns("consts"), "Parametre med testværdier", "", placeholder = "fx lambda = 2, alpha = 3"),
    if (check) textInput(ns("check"), "Tjek dit symbolske svar (valgfrit)", "", placeholder = "fx 1/lambda"),
    tags$p(class = "input-hint",
           "Skriv parametrene som navne i f(x), fx lambda*exp(-lambda*x). Formlerne vises med symbolet, og tallene regnes med testværdien. Skriv dit eget svar som udtryk i parametrene, så tjekker appen, om det giver samme tal. Prøv gerne to forskellige testværdier."))
}

mod_custom_cont_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Fordelingen",
        radioButtons(ns("mode"), NULL, c("Tæthed f(x)" = "pdf", "Fordelingsfunktion F(x)" = "cdf"), inline = TRUE),
        conditionalPanel(cond_js(ns, "mode", "pdf"),
          textInput(ns("f"), "Tæthed f(x) (c findes automatisk)", "c*x^2")),
        conditionalPanel(cond_js(ns, "mode", "cdf"),
          textInput(ns("Fx"), "Fordelingsfunktion F(x) for x i R_X", "x^3"),
          tags$p(class = "input-hint", "Tætheden findes som f(x) = F'(x) ved symbolsk differentiation.")),
        layout_columns(col_widths = c(6, 6), num_input(ns("lo"), "Fra", "0"), num_input(ns("hi"), "Til", "1")),
        tags$p(class = "input-hint", "Uendelig: skriv Inf eller -Inf. Uden for intervallet er f(x) = 0.")
      ),
      input_section("Spørgsmål",
        question_rows_ui(ns, CCONT_QUESTIONS,
          hint = "c, E[X], Var(X), σ og F(x) som formel gives altid. Tilføj kun det, opgaven spørger om. Skriv i x, fx x > 1/2 eller x^2.")),
      params_section(ns),
      input_hint
    ),
    note_ids = c("pdf", "kont-middel", "median", "betinget", "delvis-integration"),
    intro = "Til opgaver af typen \\(f(x) = cx^2\\) på \\((0, 1)\\) eller \\(F(x) = x^3\\). Giver \\(c\\), \\(E[X]\\), \\(\\operatorname{Var}(X)\\) og \\(F(x)\\) som formel, og det, du tilføjer under Spørgsmål: sandsynligheder, median, \\(E[g(X)]\\) og betingede sandsynligheder."
  )
}

CCONT_QUESTIONS <- list(
  interval = list(label = "Sandsynlighed P(a < X < b)", a = c("a:", "fx 1/2"), b = c("b:", "fx 1")),
  point    = list(label = "F(x) i et punkt", a = c("x =", "fx 0.5")),
  quantile = list(label = "Fraktil eller median", a = c("q =", "0.5 = median")),
  eg       = list(label = "E[g(X)] og Var(g(X))", a = c("g(x) =", "fx 1/x eller x^2")),
  prob     = list(label = "Sandsynlighed for en hændelse P(A)", a = c("A:", "fx x > 1/2")),
  cond     = list(label = "Betinget P(A | B)", a = c("A:", "fx x > 3/4"), b = c("givet B:", "fx x > 1/2"))
)

mod_custom_cont_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, CCONT_QUESTIONS)
    res <- reactive({
      safe_solve({
        K <- parse_consts(input$consts)
        lo <- parse_num_c(input$lo, "Fra", K); hi <- parse_num_c(input$hi, "Til", K)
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
        selectInput(ns("xdist"), "X følger",
                    c(setNames(names(CONT_DISTS), vapply(CONT_DISTS, `[[`, "", "label")), "Given PDF f_X(x)" = "egen"),
                    selected = "exponential"),
        uiOutput(ns("xparams")),
        conditionalPanel(cond_js(ns, "xdist", "egen", negate = TRUE),
          tags$p(class = "input-hint",
                 "Står parameteren som et bogstav i opgaven, fx Exponential(λ), så skriv navnet: lambda.")),
        conditionalPanel(cond_js(ns, "xdist", "egen"), density_inputs(ns, "4*x^3", "0", "1"))),
      input_section("Transformationen",
        textInput(ns("g"), "Y = g(x)", "exp(2*x)"),
        textInput(ns("h"), "Invers x = h(y) (valgfri)", "", placeholder = "fx log(y)/2"),
        tags$p(class = "input-hint",
               "Den inverse findes automatisk, når x kun står ét sted i g(x). Ellers kan du skrive den her. Rundes der op til et helt tal, så skriv ceiling(x) (eller indsæt ⌈x⌉): så er Y diskret, og siden giver PMF'en.")),
      input_section("Spørgsmål",
        question_rows_ui(ns, TRANS_QUESTIONS,
          hint = "f_Y(y), værdimængden, F_Y(y), kendt fordeling og E[Y], Var(Y) gives altid.")),
      params_section(ns, check = FALSE),
      input_hint
    ),
    note_ids = c("transformation", "kont-middel"),
    intro = "Til opgaver af typen \"Lad \\(X \\sim \\text{Exponential}(3)\\) og \\(Y = e^{2X}\\). Find \\(f_Y(y)\\)\". Giver \\(f_Y(y)\\) som færdigt udtryk med \"0 ellers\", værdimængden, \\(F_Y(y)\\) og om \\(Y\\) har en kendt standardfordeling. Ikke-monotone g, som x² og |x|, deles automatisk op. Rundes der op (ceiling(x)), er Y diskret: så vises PMF'en, og om Y er geometrisk fordelt."
  )
}

TRANS_QUESTIONS <- list(
  point = list(label = "f_Y og F_Y i et punkt", a = c("y =", "fx 2")),
  prob  = list(label = "Sandsynlighed P(A) eller P(A | B)", a = c("A:", "fx y > 7"), b = c("givet B:", "valgfri, fx x > 6"))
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
          f <- input$f; lo <- parse_num_c(input$lo, "Fra", K); hi <- parse_num_c(input$hi, "Til", K)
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
      input_section("Y (uafhængig af X)",
                    dist_picker_ui(ns("Y"), NULL, selected = "liste", cont = FALSE, allow_list = TRUE,
                                                         list_x = "0, 1, 2", list_p = "0.4, 0.3, 0.3", var = "Y")),
      input_section("Spørgsmål",
        question_rows_ui(ns, TWOINDEP_QUESTIONS,
          hint = "E[X], Var(X), E[Y], Var(Y) og den simultane tabel gives altid. Tilføj kun det, opgaven spørger om. Skriv i x og y: & er og, | er eller.")),
      input_hint
    ),
    note_ids = c("uafh-sv", "saetning-a2", "betinget", "funktion-sv"), plot = FALSE,
    intro = "Til opgaver, hvor \\(X\\) og \\(Y\\) er uafhængige og har hver sin PMF. Så er \\(P(X = x, Y = y) = P(X = x)P(Y = y)\\). Tilføj spørgsmål om hændelser i \\(x\\) og \\(y\\), betingede sandsynligheder, fordelingen af \\(Z = g(X, Y)\\) eller en kovarians."
  )
}

TWOINDEP_QUESTIONS <- list(
  prob = list(label = "Sandsynlighed P(A)", a = c("A:", "fx x < 2 & y > 1")),
  cond = list(label = "Betinget P(A | B)", a = c("A:", "fx x == 1"), b = c("givet B:", "fx x + y >= 0")),
  dist = list(label = "Fordelingen af Z = g(X, Y)", a = c("Z =", "fx x + y eller y / x")),
  cov  = list(label = "Kovarians Cov(U, V)", a = c("U =", "fx 2*x - 5*y"), b = c("V =", "fx 7*x + 4*y + 1"))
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

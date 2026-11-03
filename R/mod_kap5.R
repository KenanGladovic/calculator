# Kapitel 5: To stokastiske variable ---------------------------------------------------------

# Simultan PMF --------------------------------------------------------------------------------
JPMF_QUESTIONS <- list(
  prob   = list(label = "Sandsynlighed P(A)", a = c("A:", "fx x == 1 | y == 2")),
  cond   = list(label = "Betinget P(A | B)", a = c("A:", "fx x + y == 2"), b = c("givet B:", "fx y == 1")),
  condx  = list(label = "Betinget PMF af X givet Y = y", a = c("y =", "fx 1")),
  condy  = list(label = "Betinget PMF af Y givet X = x", a = c("x =", "fx 0")),
  expect = list(label = "Middelværdi E[g(X, Y)]", a = c("g =", "fx (1 + x)^2 eller x*y")),
  var    = list(label = "Varians Var(g(X, Y))", a = c("g =", "fx 2*x + 1")),
  cov    = list(label = "Kovarians Cov(U, V)", a = c("U =", "fx x^2"), b = c("V =", "fx y^2")),
  corr   = list(label = "Korrelation ρ(U, V)", a = c("U =", "fx x"), b = c("V =", "fx y")),
  dist   = list(label = "Fordelingen af Z = g(X, Y)", a = c("Z =", "fx abs(x) + y")),
  joint  = list(label = "Simultan PMF for (Z, W)", a = c("Z =", "fx abs(x)"), b = c("W =", "fx y")),
  indep  = list(label = "Er hændelserne A og B uafhængige?", a = c("A:", "fx x == 1"), b = c("B:", "fx y == 2"))
)

mod_jpmf_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Den simultane PMF",
        radioButtons(ns("mode"), NULL, c("Tabel" = "tabel", "Formel i x og y" = "formel",
                                         "Punkt valgt tilfældigt fra en mængde C" = "maengde")),
        conditionalPanel(sprintf("input['%s'] == 'tabel'", ns("mode")),
          layout_columns(col_widths = c(6, 6),
            textInput(ns("xv"), "Værdier af x (rækker)", "0, 1, 2"),
            textInput(ns("yv"), "Værdier af y (søjler)", "0, 1, 2")),
          textAreaInput(ns("tab"), "Tabel: én række pr. x", "0.05 0.10 0.15\n0.20 0.05 0.15\n0.05 0.15 0.10", rows = 4, resize = "vertical"),
          tags$p(class = "input-hint", "Tal adskilt med mellemrum. Skriv ? for en celle, der mangler, og giv marginalerne nedenfor.")),
        conditionalPanel(sprintf("input['%s'] == 'formel'", ns("mode")),
          textInput(ns("pexpr"), "p(x, y) =", "(2*x^2 + y^2 + 2*x^2*y + 1)/21"),
          layout_columns(col_widths = c(6, 6),
            textInput(ns("fxv"), "Værdier af x", "-1, 0, 1", placeholder = "tom: findes selv"),
            textInput(ns("fyv"), "Værdier af y", "0, 1", placeholder = "tom: findes selv")),
          tags$p(class = "input-hint", "Ukendt konstant: skriv c, fx c*(x + y). Den findes ud fra, at summen er 1. Lad værdierne stå tomme, så findes de heltal, hvor p ikke er 0.")),
        conditionalPanel(sprintf("input['%s'] == 'maengde'", ns("mode")),
          textInput(ns("setc"), "C = {(x, y) heltal :", "x^2 + abs(y) <= 2"),
          tags$p(class = "input-hint", "Skriv betingelsen for C. Siden finder selv punkterne, og hvert punkt har sandsynlighed 1/(antal punkter).")),
        tags$div(class = "input-hint cond-help",
          tags$strong("Sådan skrives en betingelse"),
          tags$table(class = "cond-table",
            tags$tr(tags$td("x² + |y| ≤ 2"), tags$td(tags$code("x^2 + abs(y) <= 2"))),
            tags$tr(tags$td("x = 1"), tags$td(tags$code("x == 1"))),
            tags$tr(tags$td("x ≠ y"), tags$td(tags$code("x != y"))),
            tags$tr(tags$td("og"), tags$td(tags$code("x >= 0 & y >= 0"))),
            tags$tr(tags$td("eller"), tags$td(tags$code("x == 1 | y == 2"))),
            tags$tr(tags$td("c på mængden"), tags$td(tags$code("c*(x^2 + abs(y) <= 2)")))),
          "En betingelse i parentes er 1, når den er sand, og 0 ellers. Brug == for lig med (ét = virker ikke).")),
      input_section("Kendte marginaler", open = FALSE, hint = "til celler med ?",
        textInput(ns("px"), "P(X = x) for hver x", "", placeholder = "fx 1/2, 1/2"),
        textInput(ns("py"), "P(Y = y) for hver y", "", placeholder = "fx 1/9, 4/9, 4/9")),
      input_section("Spørgsmål",
        question_rows_ui(ns, JPMF_QUESTIONS,
          hint = "Marginalerne, E, Var, Cov(X, Y) og uafhængighed gives altid. Tilføj kun det, opgaven spørger om. Skriv i x og y: == er lig med, & er og, | er eller.")),
      input_hint
    ),
    note_ids = c("simultan-pmf", "betinget-pmf", "uafh-to", "lotus-to", "kovarians"), plot = FALSE,
    intro = "Til opgaver med en simultan PMF \\(p_{X,Y}(x, y)\\) givet som tabel, formel eller et punkt valgt tilfældigt fra en mængde. Giver marginalerne, \\(E\\), \\(\\operatorname{Var}\\), \\(\\operatorname{Cov}(X, Y)\\) og uafhængighed. Manglende celler (?) udfyldes ud fra marginalerne."
  )
}

mod_jpmf_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, JPMF_QUESTIONS)
    res <- reactive(safe_solve({
      opt_vec <- function(t, w) if (is.null(t) || !nzchar(trimws(t))) NULL else parse_vec(t, w)
      if (identical(input$mode, "maengde")) {
        solve_joint_pmf(set_cond = input$setc, questions = qs())
      } else if (identical(input$mode, "formel")) {
        solve_joint_pmf(opt_vec(input$fxv, "Værdier af x"), opt_vec(input$fyv, "Værdier af y"), p_expr = input$pexpr, questions = qs())
      } else {
        xv <- parse_vec(input$xv, "Værdier af x"); yv <- parse_vec(input$yv, "Værdier af y")
        M <- parse_joint_table(input$tab, length(xv), length(yv))
        solve_joint_pmf(xv, yv, M, px = opt_vec(input$px, "P(X = x)"), py = opt_vec(input$py, "P(Y = y)"), questions = qs())
      }
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Simultan tæthed -----------------------------------------------------------------------------
JPDF_QUESTIONS <- list(
  prob   = list(label = "Sandsynlighed P(A)", a = c("A:", "fx y <= 2*x^2 eller x < y/2")),
  cond   = list(label = "Betinget P(A | B)", a = c("A:", "fx x > 3/4"), b = c("givet B:", "fx y < 1/2")),
  expect = list(label = "Middelværdi E[g(X, Y)]", a = c("g =", "fx x*y eller x/y")),
  var    = list(label = "Varians Var(g(X, Y))", a = c("g =", "fx 1/x^3")),
  cov    = list(label = "Kovarians Cov(U, V)", a = c("U =", "fx x"), b = c("V =", "fx y")),
  corr   = list(label = "Korrelation ρ(U, V)", a = c("U =", "fx x"), b = c("V =", "fx y")),
  condx  = list(label = "Betinget tæthed af X givet Y = y", a = c("y =", "fx 1")),
  condy  = list(label = "Betinget tæthed af Y givet X = x", a = c("x =", "fx 1/2"))
)

mod_jpdf_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Den simultane tæthed",
        textInput(ns("f"), "f(x, y) =", "2*(x + y)"),
        textInput(ns("D"), "på området", "0 < y < x < 1"),
        tags$p(class = "input-hint", "Skriv området som på eksamen, fx 0 <= y <= x^2, 0 <= x <= 1 eller x^2 + y^2 <= 1, x >= 0. Komma betyder og. Ukendt konstant: skriv c."),
        selectInput(ns("order"), "Integrationsrækkefølge", c("Automatisk" = "auto", "dy dx (x yderst)" = "dydx", "dx dy (y yderst)" = "dxdy"))),
      input_section("Spørgsmål",
        question_rows_ui(ns, JPDF_QUESTIONS, defaults = list(list(type = "expect", a = "x*y")),
          hint = "Marginalerne og uafhængighed gives altid. Hændelser skrives som uligheder i x og y, fx y <= 2*x^2.")),
      input_hint
    ),
    note_ids = c("simultan-pdf", "omraade", "betinget-pdf", "uafh-to", "uafh-generelt", "lotus-to", "kovarians"),
    intro = "Til opgaver med en simultan tæthed \\(f_{X,Y}(x, y)\\) på et område. Finder \\(c\\), de marginale tætheder og uafhængighed, og regner \\(P(A)\\), \\(E[g(X, Y)]\\) og betingede tætheder som dobbeltintegraler med grænser og en skitse af integrationsområdet."
  )
}

mod_jpdf_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, JPDF_QUESTIONS, n_default = 1)
    res <- reactive(safe_solve(solve_joint_pdf(input$f, input$D, qs(), order = input$order %||% "auto"))) |> debounce(500)
    bind_result(output, res)
  })
}

# Kovarians og varians af summer -----------------------------------------------------------------
mod_cov_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Udtrykkene",
        layout_columns(col_widths = c(6, 6), textInput(ns("U"), "U =", "x + y"), textInput(ns("V"), "V =", "x - y")),
        tags$p(class = "input-hint", "Skriv i x og y (og z), fx 2*x - 5*y + 1 eller x - y^2.")),
      input_section("Hvad kendes?",
        radioButtons(ns("mode"), NULL, c("X og Y er uafhængige med kendte fordelinger" = "fordelinger", "Var(X), Var(Y) og Cov(X, Y) er givet" = "tal")),
        conditionalPanel(sprintf("input['%s'] == 'tal'", ns("mode")),
          layout_columns(col_widths = c(6, 6), num_input(ns("vx"), "Var(X)", "0.61"), num_input(ns("vy"), "Var(Y)", "0.69")),
          num_input(ns("cxy"), "Cov(X, Y)", "0"),
          tags$p(class = "input-hint", "Cov(X, Y) = 0, når X og Y er uafhængige."),
          layout_columns(col_widths = c(6, 6), num_input(ns("ex"), "E[X] (valgfri)", "", placeholder = "fx 1.3"), num_input(ns("ey"), "E[Y] (valgfri)", "", placeholder = "fx 1"))),
        conditionalPanel(sprintf("input['%s'] == 'fordelinger'", ns("mode")),
          dist_picker_ui(ns("X"), "X følger", selected = "exponential", allow_list = TRUE, var = "X"),
          dist_picker_ui(ns("Y"), "Y følger (uafhængig af X)", selected = "exponential", allow_list = TRUE, var = "Y"),
          checkboxInput(ns("use_z"), "Også en tredje variabel Z", FALSE),
          conditionalPanel(sprintf("input['%s']", ns("use_z")),
            dist_picker_ui(ns("Z"), "Z følger (uafhængig af X og Y)", selected = "exponential", allow_list = TRUE, var = "Z")))),
      input_hint
    ),
    note_ids = c("kovarians", "uafh-generelt", "saetning-a2", "gamma-funktion"), plot = FALSE,
    intro = "Til opgaver som \\(\\operatorname{Cov}(X + Y, X - Y)\\), \\(\\operatorname{Var}(2X - Y)\\) og \\(\\rho(U, V)\\). Bruger regnereglerne for kovarians, eller momenterne \\(E[X^k]\\), når \\(U\\) og \\(V\\) har kvadrater og \\(X\\) og \\(Y\\) er uafhængige."
  )
}

mod_cov_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "1"), selected = "exponential")
    Y <- dist_picker_server("Y", defaults = list(lambda = "2"), selected = "exponential")
    Z <- dist_picker_server("Z", defaults = list(lambda = "1"), selected = "exponential")
    res <- reactive(safe_solve({
      if (identical(input$mode, "tal")) {
        solve_cov(input$U, input$V, "tal", VX = parse_num(input$vx, "Var(X)"), VY = parse_num(input$vy, "Var(Y)"),
                  CXY = parse_num(input$cxy, "Cov(X, Y)"), EX = opt_num(input$ex, "E[X]"), EY = opt_num(input$ey, "E[Y]"))
      } else {
        d <- list(x = X(), y = Y())
        if (isTRUE(input$use_z)) d$z <- Z()
        solve_cov(input$U, input$V, "fordelinger", dists = d)
      }
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Betinget forventning og total varians --------------------------------------------------------
mod_totvar_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Modellen i to trin",
        dist_picker_ui(ns("X"), "X følger", selected = "exponential"),
        selectInput(ns("ydist"), "Givet X = x følger Y", setNames(names(Y_GIVEN_X), vapply(Y_GIVEN_X, `[[`, "", "label")), selected = "normal"),
        uiOutput(ns("yparams")),
        tags$p(class = "input-hint", "Skriv Y's parametre som udtryk i x, fx middelværdi x og varians 1.")),
      input_hint
    ),
    note_ids = c("total-varians"), plot = FALSE,
    intro = "Til opgaver, hvor \\(Y\\) afhænger af \\(X\\) i to trin, fx \\(Y \\mid X = x \\sim N(x, 1)\\). Giver \\(E[Y \\mid X]\\), \\(\\operatorname{Var}(Y \\mid X)\\), og \\(E[Y]\\) og \\(\\operatorname{Var}(Y)\\) med loven om total forventning og total varians."
  )
}

mod_totvar_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "3"), selected = "exponential")
    output$yparams <- renderUI({
      req(input$ydist)
      pars <- Y_GIVEN_X[[input$ydist]]$params
      do.call(layout_columns, c(list(col_widths = if (length(pars) == 1) 12 else c(6, 6)),
        lapply(names(pars), function(nm) textInput(session$ns(paste0("y_", nm)), pars[[nm]], SIM_Y_DEFAULTS[[input$ydist]][[nm]]))))
    })
    res <- reactive(safe_solve({
      req(input$ydist)
      x <- X()
      if (x$kind != "dist") stop("Vælg en standardfordeling for X.", call. = FALSE)
      pars <- names(Y_GIVEN_X[[input$ydist]]$params)
      ye <- lapply(setNames(pars, pars), function(nm) input[[paste0("y_", nm)]] %||% SIM_Y_DEFAULTS[[input$ydist]][[nm]])
      solve_total_var(x$dist, x$P, input$ydist, ye)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Kapitel 5: To stokastiske variable ---------------------------------------------------------

# Simultan PMF --------------------------------------------------------------------------------
JPMF_QUESTIONS <- list(
  prob   = list(label = "Probability P(A)", a = c("A:", "e.g. x == 1 | y == 2")),
  cond   = list(label = "Conditional P(A | B)", a = c("A:", "e.g. x + y == 2"), b = c("given B:", "e.g. y == 1")),
  condx  = list(label = "Conditional PMF of X given Y = y", a = c("y =", "e.g. 1")),
  condy  = list(label = "Conditional PMF of Y given X = x", a = c("x =", "e.g. 0")),
  expect = list(label = "Expected value E[g(X, Y)]", a = c("g =", "e.g. (1 + x)^2 or x*y")),
  var    = list(label = "Variance Var(g(X, Y))", a = c("g =", "e.g. 2*x + 1")),
  cov    = list(label = "Covariance Cov(U, V)", a = c("U =", "e.g. x^2"), b = c("V =", "e.g. y^2")),
  corr   = list(label = "Korrelation ρ(U, V)", a = c("U =", "e.g. x"), b = c("V =", "e.g. y")),
  dist   = list(label = "Distribution of Z = g(X, Y)", a = c("Z =", "e.g. abs(x) + y")),
  joint  = list(label = "Joint PMF of (Z, W)", a = c("Z =", "e.g. abs(x)"), b = c("W =", "e.g. y")),
  indep  = list(label = "Are the events A and B independent?", a = c("A:", "e.g. x == 1"), b = c("B:", "e.g. y == 2"))
)

mod_jpmf_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The joint PMF",
        radioButtons(ns("mode"), NULL, c("Table" = "tabel", "Formula in x and y" = "formel",
                                         "Point chosen at random from a set C" = "maengde")),
        conditionalPanel(cond_js(ns, "mode", "tabel"),
          layout_columns(col_widths = c(6, 6),
            textInput(ns("xv"), "Values of x (rows)", "0, 1, 2"),
            textInput(ns("yv"), "Values of y (columns)", "0, 1, 2")),
          textAreaInput(ns("tab"), "Table: one row per x", "0.05 0.10 0.15\n0.20 0.05 0.15\n0.05 0.15 0.10", rows = 4,
                        resize = "vertical"),
          tags$p(class = "input-hint",
                 "Numbers separated by spaces. Write ? for a missing cell, and give the marginals below.")),
        conditionalPanel(cond_js(ns, "mode", "formel"),
          textInput(ns("pexpr"), "p(x, y) =", "(2*x^2 + y^2 + 2*x^2*y + 1)/21"),
          layout_columns(col_widths = c(6, 6),
            textInput(ns("fxv"), "Values of x", "-1, 0, 1", placeholder = "empty: found automatically"),
            textInput(ns("fyv"), "Values of y", "0, 1", placeholder = "empty: found automatically")),
          tags$p(class = "input-hint",
                 "Unknown constant: write c, e.g. c*(x + y). It is found from the sum being 1. Leave the values empty to find the integers where p is not 0.")),
        conditionalPanel(cond_js(ns, "mode", "maengde"),
          textInput(ns("setc"), "C = {(x, y) heltal :", "x^2 + abs(y) <= 2"),
          tags$p(class = "input-hint",
                 "Write the condition for C. The page finds the points itself, and each point has probability 1/(number of points).")),
        tags$div(class = "input-hint cond-help",
          tags$strong("How to write a condition"),
          tags$table(class = "cond-table",
            tags$tr(tags$td("x² + |y| ≤ 2"), tags$td(tags$code("x^2 + abs(y) <= 2"))),
            tags$tr(tags$td("x = 1"), tags$td(tags$code("x == 1"))),
            tags$tr(tags$td("x ≠ y"), tags$td(tags$code("x != y"))),
            tags$tr(tags$td("and"), tags$td(tags$code("x >= 0 & y >= 0"))),
            tags$tr(tags$td("or"), tags$td(tags$code("x == 1 | y == 2"))),
            tags$tr(tags$td("c on the set"), tags$td(tags$code("c*(x^2 + abs(y) <= 2)")))),
          "A condition in brackets is 1 when it is true, and 0 otherwise. Use == for equal to (a single = does not work).")),
      input_section("Known marginals", open = FALSE, hint = "for cells with ?",
        textInput(ns("px"), "P(X = x) for each x", "", placeholder = "e.g. 1/2, 1/2"),
        textInput(ns("py"), "P(Y = y) for each y", "", placeholder = "e.g. 1/9, 4/9, 4/9")),
      input_section("Questions",
        question_rows_ui(ns, JPMF_QUESTIONS,
          hint = "The marginals, E, Var, Cov(X, Y) and independence are always given. Add only what the problem asks. Write in x and y: == is equal to, & is and, | is or.")),
      input_hint
    ),
    note_ids = c("simultan-pmf", "betinget-pmf", "uafh-to", "lotus-to", "kovarians"), plot = FALSE,
    intro = "For problems with a joint PMF \\(p_{X,Y}(x, y)\\) given as a table, a formula or a point chosen at random from a set. Gives the marginals, \\(E\\), \\(\\operatorname{Var}\\), \\(\\operatorname{Cov}(X, Y)\\) and independence. Missing cells (?) are filled in from the marginals."
  )
}

mod_jpmf_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, JPMF_QUESTIONS)
    res <- reactive(safe_solve({
      if (identical(input$mode, "maengde")) {
        solve_joint_pmf(set_cond = input$setc, questions = qs())
      } else if (identical(input$mode, "formel")) {
        solve_joint_pmf(opt_vec(input$fxv, "Values of x"), opt_vec(input$fyv, "Values of y"), p_expr = input$pexpr,
                        questions = qs())
      } else {
        xv <- parse_vec(input$xv, "Values of x"); yv <- parse_vec(input$yv, "Values of y")
        M <- parse_joint_table(input$tab, length(xv), length(yv))
        solve_joint_pmf(xv, yv, M, px = opt_vec(input$px, "P(X = x)"), py = opt_vec(input$py, "P(Y = y)"),
                        questions = qs())
      }
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Simultan tæthed -----------------------------------------------------------------------------
JPDF_QUESTIONS <- list(
  prob   = list(label = "Probability P(A)", a = c("A:", "e.g. y <= 2*x^2 or x < y/2")),
  cond   = list(label = "Conditional P(A | B)", a = c("A:", "e.g. x > 3/4"), b = c("given B:", "e.g. y < 1/2")),
  expect = list(label = "Expected value E[g(X, Y)]", a = c("g =", "e.g. x*y or x/y")),
  var    = list(label = "Variance Var(g(X, Y))", a = c("g =", "e.g. 1/x^3")),
  cov    = list(label = "Covariance Cov(U, V)", a = c("U =", "e.g. x"), b = c("V =", "e.g. y")),
  corr   = list(label = "Korrelation ρ(U, V)", a = c("U =", "e.g. x"), b = c("V =", "e.g. y")),
  condx  = list(label = "Conditional PDF of X given Y = y", a = c("y =", "e.g. 1")),
  condy  = list(label = "Conditional PDF of Y given X = x", a = c("x =", "e.g. 1/2"))
)

mod_jpdf_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The joint PDF",
        textInput(ns("f"), "f(x, y) =", "2*(x + y)"),
        textInput(ns("D"), "on the joint range R_XY (where f > 0)", "0 < y < x < 1"),
        tags$p(class = "input-hint",
               "Write R_XY as in the exam, e.g. 0 <= y <= x^2, 0 <= x <= 1 or x^2 + y^2 <= 1, x >= 0. A comma means and. Unknown constant: write c."),
        selectInput(ns("order"), "Order of integration",
                    c("Automatic" = "auto", "dy dx (x outermost)" = "dydx", "dx dy (y outermost)" = "dxdy"))),
      input_section("Questions",
        question_rows_ui(ns, JPDF_QUESTIONS, defaults = list(list(type = "expect", a = "x*y")),
          hint = "The marginals and independence are always given. Events are written as inequalities in x and y, e.g. y <= 2*x^2.")),
      input_hint
    ),
    note_ids = c("simultan-pdf", "omraade", "betinget-pdf", "uafh-to", "uafh-generelt", "lotus-to", "kovarians"),
    intro = "For problems with a joint PDF \\(f_{X,Y}(x, y)\\) on its joint range \\(R_{XY}\\). Finds \\(c\\), the marginal PDFs and independence, and computes \\(P(A)\\), \\(E[g(X, Y)]\\) and conditional PDFs as double integrals with limits and a sketch of the region of integration \\(D = R_{XY} \\cap A\\)."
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
      input_section("The expressions",
        layout_columns(col_widths = c(6, 6), textInput(ns("U"), "U =", "x + y"), textInput(ns("V"), "V =", "x - y")),
        tags$p(class = "input-hint", "Write in x and y (and z), e.g. 2*x - 5*y + 1 or x - y^2.")),
      input_section("What is known?",
        radioButtons(ns("mode"), NULL,
                     c("X and Y are independent with known distributions" = "fordelinger",
                       "Var(X), Var(Y) and Cov(X, Y) are given" = "tal")),
        conditionalPanel(cond_js(ns, "mode", "tal"),
          layout_columns(col_widths = c(6, 6), num_input(ns("vx"), "Var(X)", "0.61"),
                         num_input(ns("vy"), "Var(Y)", "0.69")),
          num_input(ns("cxy"), "Cov(X, Y)", "0"),
          tags$p(class = "input-hint", "Cov(X, Y) = 0 when X and Y are independent."),
          layout_columns(col_widths = c(6, 6), num_input(ns("ex"), "E[X] (optional)", "", placeholder = "e.g. 1.3"),
                         num_input(ns("ey"), "E[Y] (optional)", "", placeholder = "e.g. 1"))),
        conditionalPanel(cond_js(ns, "mode", "fordelinger"),
          dist_picker_ui(ns("X"), "X follows", selected = "exponential", allow_list = TRUE, var = "X"),
          dist_picker_ui(ns("Y"), "Y follows (independent of X)", selected = "exponential", allow_list = TRUE, var = "Y"),
          checkboxInput(ns("use_z"), "Also a third variable Z", FALSE),
          conditionalPanel(sprintf("input['%s']", ns("use_z")),
            dist_picker_ui(ns("Z"), "Z follows (independent of X and Y)", selected = "exponential", allow_list = TRUE,
                           var = "Z")))),
      input_hint
    ),
    note_ids = c("kovarians", "uafh-generelt", "saetning-a2", "gamma-funktion"), plot = FALSE,
    intro = "For problems such as \\(\\operatorname{Cov}(X + Y, X - Y)\\), \\(\\operatorname{Var}(2X - Y)\\) and \\(\\rho(U, V)\\). Uses the rules for covariance, or the moments \\(E[X^k]\\) when \\(U\\) and \\(V\\) contain squares and \\(X\\) and \\(Y\\) are independent."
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
                  CXY = parse_num(input$cxy, "Cov(X, Y)"), EX = opt_num(input$ex, "E[X]"),
                  EY = opt_num(input$ey, "E[Y]"))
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
      input_section("The model in two stages",
        dist_picker_ui(ns("X"), "X follows", selected = "exponential"),
        selectInput(ns("ydist"), "Given X = x, Y follows",
                    setNames(names(Y_GIVEN_X), vapply(Y_GIVEN_X, `[[`, "", "label")), selected = "normal"),
        uiOutput(ns("yparams")),
        tags$p(class = "input-hint", "Write Y's parameters as expressions in x, e.g. mean x and variance 1.")),
      input_hint
    ),
    note_ids = c("total-varians"), plot = FALSE,
    intro = "For problems where \\(Y\\) depends on \\(X\\) in two stages, e.g. \\(Y \\mid X = x \\sim N(x, 1)\\). Gives \\(E[Y \\mid X]\\), \\(\\operatorname{Var}(Y \\mid X)\\), and \\(E[Y]\\) and \\(\\operatorname{Var}(Y)\\) by the law of total expectation and total variance."
  )
}

mod_totvar_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "3"), selected = "exponential")
    output$yparams <- renderUI({
      req(input$ydist)
      y_given_x_inputs(session$ns, input$ydist)
    })
    res <- reactive(safe_solve({
      req(input$ydist)
      x <- X()
      if (x$kind != "dist") stop("Choose a special distribution for X.", call. = FALSE)
      solve_total_var(x$dist, x$P, input$ydist, read_y_given_x(input, input$ydist))
    })) |> debounce(400)
    bind_result(output, res)
  })
}

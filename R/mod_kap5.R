# Kapitel 5: To stokastiske variable ---------------------------------------------------------

# Simultan PMF --------------------------------------------------------------------------------
JPMF_QUESTIONS <- list(
  prob     = list(group = "Probability", label = "Probability P(A)", a = c("A:", "e.g. abs(x) == y or x == 1 | y == 2")),
  cond     = list(group = "Probability", label = "Conditional P(A | B)", a = c("A:", "e.g. x + y == 2"), b = c("given B:", "e.g. y == 1")),
  sdist    = list(group = "Distribution", label = "Which special distribution does X / Y / g(X, Y) have?",
                  a = c("Of:", "X, Y or e.g. abs(x) + y")),
  dist     = list(group = "Distribution", label = "Distribution of Z = g(X, Y)", a = c("Z =", "e.g. abs(x) + y")),
  joint    = list(group = "Distribution", label = "Joint PMF of (Z, W)", a = c("Z =", "e.g. abs(x)"), b = c("W =", "e.g. y")),
  condyall = list(group = "Conditional", label = "Conditional PMF P(Y | X) for all x"),
  condxall = list(group = "Conditional", label = "Conditional PMF P(X | Y) for all y"),
  condy    = list(group = "Conditional", label = "Conditional PMF of Y given X = x, and E[Y | X = x]", a = c("x =", "e.g. 0")),
  condx    = list(group = "Conditional", label = "Conditional PMF of X given Y = y, and E[X | Y = y]", a = c("y =", "e.g. 1")),
  expect   = list(group = "Expectation and covariance", label = "Expected value E[g(X, Y)]", a = c("g =", "e.g. (1 + x)^2 or x*y")),
  var      = list(group = "Expectation and covariance", label = "Variance Var(g(X, Y))", a = c("g =", "e.g. 2*x + 1")),
  cov      = list(group = "Expectation and covariance", label = "Covariance Cov(U, V)", a = c("U =", "e.g. x^2"), b = c("V =", "e.g. y^2")),
  corr     = list(group = "Expectation and covariance", label = "Correlation ρ(U, V)", a = c("U =", "e.g. x"), b = c("V =", "e.g. y")),
  cov0     = list(group = "Expectation and covariance", label = "Find s so that Cov(X, Y) = 0 (parameter in the table)"),
  indepxy  = list(group = "Independence", label = "Are X and Y independent?", a = c("Z =", "empty: X, or e.g. abs(x)"),
                  b = c("W =", "empty: Y")),
  indep    = list(group = "Independence", label = "Are the events A and B independent?", a = c("A:", "e.g. x == 1"), b = c("B:", "e.g. y == 2"))
)

mod_jpmf_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The joint PMF",
        radioButtons(ns("mode"), NULL, c("Table" = "tabel", "Formula in x and y" = "formel",
                                         "Point chosen at random from a set C" = "maengde")),
        conditionalPanel(cond_js(ns, "mode", "tabel"),
          radioButtons(ns("orient"), "The table has", c("x in rows" = "rows", "x in columns" = "cols"), inline = TRUE),
          layout_columns(col_widths = c(6, 6),
            textInput(ns("xv"), "Values of x", "0, 1, 2"),
            textInput(ns("yv"), "Values of y", "0, 1, 2")),
          textAreaInput(ns("tab"), "Table: one line per row", "0.05 0.10 0.15\n0.20 0.05 0.15\n0.05 0.15 0.10", rows = 4,
                        resize = "vertical"),
          tags$p(class = "input-hint",
                 "Numbers separated by spaces. Write ? for a missing cell, and give the marginals below. A cell may contain one letter, e.g. 0.48 - s (see Parameter in the table).")),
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
          "A condition in brackets is 1 when it is true, and 0 otherwise. In the formula and the set C, use == for equal to. In the questions you may also write |x| = y and the words 'and' and 'or'.")),
      conditionalPanel(cond_js(ns, "mode", "tabel"),
        input_section("Parameter in the table", open = FALSE, hint = "for a letter such as s in the cells",
          textInput(ns("prange"), "Interval for the parameter (optional)", "", placeholder = "e.g. 0 < s < 0.48"),
          textInput(ns("pval"), "Value of the parameter (optional)", "", placeholder = "e.g. 0.38"),
          tags$p(class = "input-hint",
                 "The marginals, E, Var, Cov and P(A) are given as expressions in the parameter. The value is used to recognize a marginal that depends on it, and for the other questions."))),
      input_section("Given in the problem", open = FALSE, hint = "a marginal PMF the problem gives",
        textInput(ns("px"), "P(X = x) =", "", placeholder = "e.g. 1/2, 1/2 or (2*x^2 + 1)/7"),
        textInput(ns("py"), "P(Y = y) =", "", placeholder = "e.g. 1/9, 4/9, 4/9"),
        tags$p(class = "input-hint",
               "Numbers (one for each value) or a formula in x (or y). It is checked against the joint PMF and then used directly. With ? in the table, the missing cells are filled in from it.")),
      uiOutput(ns("preview")),
      input_section("Questions",
        question_rows_ui(ns, JPMF_QUESTIONS,
          hint = "Add the questions in the order of the problem. The answers come first, and E, Var, Cov(X, Y) and independence are folded under Also computed. Write events in x and y: |x| = y, x = 1 and y = 0, x = 1 or y = 2 (or in R: abs(x) == y, &, |).")),
      input_hint
    ),
    note_ids = c("simultan-pmf", "marginal-genkend", "betinget-pmf", "uafh-to", "lotus-to", "kovarians"), plot = FALSE,
    intro = "For problems with a joint PMF \\(p_{X,Y}(x, y)\\) given as a table, a formula or a point chosen at random from a set. Add the questions of the problem: \\(P(A)\\), which special distribution \\(X\\) or \\(Y\\) has, the conditional PMF for all \\(x\\), independence and more. Missing cells (?) are filled in from the marginals. A cell may contain a parameter such as \\(s\\), e.g. \\(0.48 - s\\)."
  )
}

mod_jpmf_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, JPMF_QUESTIONS)
    res <- reactive(safe_solve({
      if (identical(input$mode, "maengde")) {
        solve_joint_pmf(set_cond = input$setc, px = input$px, py = input$py, questions = qs())
      } else if (identical(input$mode, "formel")) {
        solve_joint_pmf(opt_vec(input$fxv, "Values of x"), opt_vec(input$fyv, "Values of y"), p_expr = input$pexpr,
                        px = input$px, py = input$py, questions = qs())
      } else {
        xv <- parse_vec(input$xv, "Values of x"); yv <- parse_vec(input$yv, "Values of y")
        # x i søjlerne: rækkerne er y, så tabellen transponeres til rækker = x
        cols <- identical(input$orient, "cols")
        cells <- if (cols) t(parse_joint_cells(input$tab, length(yv), length(xv), "y")) else parse_joint_cells(input$tab, length(xv), length(yv))
        if (length(joint_param_name(cells))) {
          solve_joint_pmf_param(xv, yv, cells, range = input$prange, value = input$pval, questions = qs())
        } else {
          M <- if (cols) t(parse_joint_table(input$tab, length(yv), length(xv), "y")) else parse_joint_table(input$tab, length(xv), length(yv))
          solve_joint_pmf(xv, yv, M, px = input$px, py = input$py, questions = qs())
        }
      }
    })) |> debounce(400)
    bind_result(output, res)
    # Den indtastede PMF som tabel med marginaler og sum, regnet som i løseren (så en tastefejl ses med det samme)
    output$preview <- renderUI({
      r <- res()
      if (is.null(r$table) || is.null(r$answers)) return(NULL)
      tags$div(class = "jpmf-preview", tags$p(class = "input-hint", "The joint PMF as read, with marginals:"), table_tag(r$table))
    })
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
      input_section("What is given?",
        radioButtons(ns("mode"), NULL, c("The joint PDF f(x, y)" = "simultan",
                                         "X and Y are independent and given separately" = "uafh"))),
      conditionalPanel(cond_js(ns, "mode", "simultan"),
        input_section("The joint PDF",
          textInput(ns("f"), "f(x, y) =", "2*(x + y)"),
          textInput(ns("D"), "on the joint range R_XY (where f > 0)", "0 < y < x < 1"),
          tags$p(class = "input-hint",
                 "Write R_XY as in the exam, e.g. 0 <= y <= x^2, 0 <= x <= 1 or x^2 + y^2 <= 1, x >= 0. A comma means and. Unknown constant: write c."),
          selectInput(ns("order"), "Order of integration",
                      c("Automatic" = "auto", "dy dx (x outermost)" = "dydx", "dx dy (y outermost)" = "dxdy")))),
      conditionalPanel(cond_js(ns, "mode", "uafh"),
        input_section("X", indep_var_ui(ns, "X", "dist", "1/3*exp(-x/3)", "0", "Inf")),
        input_section("Y (independent of X)", indep_var_ui(ns, "Y", "cdf", "y^2", "0", "1")),
        tags$p(class = "input-hint",
               "Write the PDF or CDF on its range (From–To) in x for X and in y for Y. Infinity: Inf.")),
      input_section("Questions",
        question_rows_ui(ns, JPDF_QUESTIONS, defaults = list(list(type = "expect", a = "x*y")),
          hint = "The marginals and independence are always given. Events are written as inequalities in x and y, e.g. y <= 2*x^2.")),
      input_hint
    ),
    note_ids = c("simultan-pdf", "omraade", "betinget-pdf", "uafh-to", "uafh-generelt", "lotus-to", "kovarians"),
    intro = "For problems with a joint PDF \\(f_{X,Y}(x, y)\\) on its joint range \\(R_{XY}\\). Finds \\(c\\), the marginal PDFs and independence, and computes \\(P(A)\\), \\(E[g(X, Y)]\\) and conditional PDFs as double integrals with limits and a sketch of the region of integration \\(D = R_{XY} \\cap A\\). If \\(X\\) and \\(Y\\) are independent and given separately (a standard distribution, a PDF or a CDF), the joint PDF is the product, and \\(E[g(X)h(Y)] = E[g(X)]\\,E[h(Y)]\\) is used."
  )
}

# Én uafhængig variabel: standardfordeling, PDF eller CDF på et interval
indep_var_ui <- function(ns, V, kind, f, lo, hi) {
  k <- paste0(V, "_kind")
  tagList(
    selectInput(ns(k), sprintf("%s is given by", V),
                c("A standard distribution" = "dist", "Its PDF" = "pdf", "Its CDF" = "cdf"), selected = kind),
    conditionalPanel(cond_js(ns, k, "dist"), dist_picker_ui(ns(V), NULL, selected = "exponential", disc = FALSE)),
    conditionalPanel(cond_js(ns, k, "dist", negate = TRUE),
      textInput(ns(paste0(V, "_f")), sprintf("f_%s or F_%s in %s", V, V, tolower(V)), f),
      layout_columns(col_widths = c(6, 6), num_input(ns(paste0(V, "_lo")), "From", lo),
                     num_input(ns(paste0(V, "_hi")), "To", hi))))
}

mod_jpdf_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    qs <- question_rows_server(input, session, JPDF_QUESTIONS, n_default = 1)
    dX <- dist_picker_server("X", defaults = list(lambda = "1/3"), selected = "exponential")
    dY <- dist_picker_server("Y", defaults = list(lambda = "1"), selected = "exponential")
    spec_of <- function(V, d) {
      kind <- input[[paste0(V, "_kind")]] %||% "dist"
      if (kind == "dist") return(d())
      list(kind = kind, f = input[[paste0(V, "_f")]], lo = parse_num(input[[paste0(V, "_lo")]], sprintf("%s: From", V)),
           hi = parse_num(input[[paste0(V, "_hi")]], sprintf("%s: To", V)))
    }
    res <- reactive(safe_solve({
      if (identical(input$mode, "uafh")) {
        solve_joint_indep(spec_of("X", dX), spec_of("Y", dY), qs(), order = input$order %||% "auto")
      } else {
        solve_joint_pdf(input$f, input$D, qs(), order = input$order %||% "auto")
      }
    })) |> debounce(500)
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
                           var = "Z")),
          tags$p(class = "input-hint", "A parameter may be a letter: λ (or lambda), theta, mu, sigma2, p, a, b, or e.g. 2*lambda or 1/theta. The same letter in X and Y is the same parameter. The answer is then a formula."),
          textInput(ns("value"), "Value of the parameter (optional)", "", placeholder = "e.g. λ = 2, or λ = 2, θ = 3"),
          tags$p(class = "input-hint", "Only for letters: the formula is also shown with this number."))),
      input_hint
    ),
    note_ids = c("kovarians", "uafh-generelt", "saetning-a2", "gamma-funktion"), plot = FALSE,
    intro = "For problems such as \\(\\operatorname{Cov}(X + Y, X - Y)\\), \\(\\operatorname{Var}(2X - Y)\\) and \\(\\rho(U, V)\\). Uses the rules for covariance, or the moments \\(E[X^k]\\) when \\(U\\) and \\(V\\) contain squares and \\(X\\) and \\(Y\\) are independent. A parameter may be a letter such as \\(\\lambda\\)."
  )
}

mod_cov_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "1"), selected = "exponential", letters = TRUE)
    Y <- dist_picker_server("Y", defaults = list(lambda = "2"), selected = "exponential", letters = TRUE)
    Z <- dist_picker_server("Z", defaults = list(lambda = "1"), selected = "exponential", letters = TRUE)
    res <- reactive(safe_solve({
      if (identical(input$mode, "tal")) {
        solve_cov(input$U, input$V, "tal", VX = parse_num(input$vx, "Var(X)"), VY = parse_num(input$vy, "Var(Y)"),
                  CXY = parse_num(input$cxy, "Cov(X, Y)"), EX = opt_num(input$ex, "E[X]"),
                  EY = opt_num(input$ey, "E[Y]"))
      } else {
        d <- list(x = X(), y = Y())
        if (isTRUE(input$use_z)) d$z <- Z()
        solve_cov(input$U, input$V, "fordelinger", dists = d, value = input$value)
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

# Fordelingen af Z = g(X, Y) med CDF-metoden ------------------------------------------------------------

cdfz_var_ui <- function(ns, V, selected, lam, b) {
  k <- tolower(V)
  layout_columns(col_widths = c(7, 5),
    selectInput(ns(paste0(k, "dist")), sprintf("%s follows", V),
                c("Exponential(λ)" = "exp", "Uniform(0, b)" = "unif"), selected = selected),
    tagList(
      conditionalPanel(cond_js(ns, paste0(k, "dist"), "exp"), num_input(ns(paste0(k, "lam")), "λ =", lam)),
      conditionalPanel(cond_js(ns, paste0(k, "dist"), "unif"), num_input(ns(paste0(k, "b")), "b =", b))))
}

mod_cdfz_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("X and Y (independent)",
        cdfz_var_ui(ns, "X", "exp", "1", "1"), cdfz_var_ui(ns, "Y", "exp", "1", "1")),
      input_section("Z",
        selectInput(ns("transform"), "Z =", setNames(names(CDFZ_TRANSFORMS), CDFZ_TRANSFORMS), selected = "ratio_sum"),
        textInput(ns("show"), "Show that Z has the distribution (optional)", "", placeholder = "e.g. Uniform(0, 1) or Gamma(2, 1)")),
      input_hint
    ),
    note_ids = c("cdf-metode", "omraade", "uafh-generelt"),
    intro = "For \"find the distribution of Z\" and \"show that Z has a Uniform(0, 1)-distribution\" with two independent variables. Finds \\(F_Z(z) = P(Z \\le z)\\) with \\(z\\) as a letter: the event as an inequality in \\(x\\) and \\(y\\), the double integral with primitives, and \\(f_Z\\) and the name of the distribution."
  )
}

mod_cdfz_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      req(input$xdist, input$ydist, input$transform)
      par <- function(k) if (input[[paste0(k, "dist")]] == "exp") input[[paste0(k, "lam")]] else input[[paste0(k, "b")]]
      solve_cdfz(input$xdist, par("x"), input$ydist, par("y"), input$transform, input$show %||% "")
    })) |> debounce(300)
    bind_result(output, res)
  })
}

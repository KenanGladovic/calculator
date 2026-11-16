# Hurtige opslag: Φ(x), Φ⁻¹(p) og (n k) ----------------------------------------------
#
# Én fane pr. opslag, hver med samme opbygning som resten af appen (calc_page):
# input i sidepanelet, svar og mellemregninger på papiret. Hver fane er sit eget
# undermodul ("phi", "phiinv", "choose").

# Tomt felt giver standardværdien, fx μ = 0
num_or <- function(txt, default, what) {
  v <- opt_num(txt, what)
  if (is.na(v)) default else v
}

normal_param_inputs <- function(ns) {
  tagList(
    layout_columns(col_widths = c(6, 6),
      num_input(ns("mu"), "μ", "0"),
      num_input(ns("sigma2"), "σ² = Var(X)", "1")),
    tags$p(class = "input-hint",
           "Leave μ = 0 and σ² = 1 for the standard normal distribution Z. Other values are standardized automatically.")
  )
}

quick_tab_title <- function(symbol, what) {
  tags$span(class = "quick-tab", tags$span(class = "quick-symbol", symbol), tags$span(class = "quick-what", what))
}

# Opslagstabel: R-funktioner med bogens parametre (fra R_FUNS i utils_dists.R)
r_table_ui <- function() {
  row <- function(key) {
    f <- R_FUNS[[key]]
    tags$tr(class = if (isTRUE(f$star)) "r-star",
      tags$td(class = "rules-what", f$name, if (isTRUE(f$star)) tags$sup("*")),
      lapply(c(f$cdf, f$pdf, f$q, f$r), function(v) tags$td(tags$code(v))))
  }
  group <- function(title, keys) {
    list(tags$tr(class = "r-group", tags$th(colspan = 5, title)), lapply(keys, row))
  }
  tags$div(class = "start-help r-table-page",
    tags$p(class = "page-intro",
           "The R functions for the course's distributions, written with the parameters from [IPSR]. The first letter tells what the function gives: p = CDF, d = PMF/PDF, q = quantile, r = simulation."),
    tags$div(class = "table-wrap",
      tags$table(class = "rules r-table",
        tags$thead(tags$tr(tags$th("Distribution"), tags$th("CDF  P(X ≤ x)"), tags$th("PMF/PDF"), tags$th("Quantile"),
                           tags$th("Simulation"))),
        tags$tbody(
          group("Discrete", c("bernoulli", "binomial", "geometric", "pascal", "hypergeometric", "poisson")),
          group("Continuous", c("uniform", "exponential", "normal", "gamma", "chisq", "t"))))),
    tags$h3("Remarks"),
    tags$ul(class = "r-notes",
      tags$li(tags$b("* Geometric and Pascal: R counts the number of failures, [IPSR] counts the number of trials."),
              " Therefore 1 (or m) is subtracted from x in the p and d functions, and 1 (or m) is added in the q and r functions. All calculators in the app do this automatically."),
      tags$li(tags$code("x"), ": the value you insert.", tags$code("q"), ": the probability of the quantile.",
              tags$code("N"), ": the number of repetitions in a simulation."),
      tags$li(tags$code("fg"), ": degrees of freedom. It is just the parameter, see the definition of the distribution."),
      tags$li("Normal: R wants the standard deviation σ, not the variance σ². If you know σ², write",
              tags$code("sqrt(σ²)"), "."),
      tags$li("Gamma and Exponential use the rate λ, as in [IPSR]. Feel free to write", tags$code("rate = λ"),
              " to be safe."),
      tags$li("Hypergeometric: b, r, k in [IPSR] correspond to R's m, n, k."),
      tags$li("Tail probability P(X > x):", tags$code("1 - pnorm(x, μ, σ)"), " or ",
              tags$code("pnorm(x, μ, σ, lower.tail = FALSE)"), "."))
  )
}

mod_quick_ui <- function(id) {
  ns <- NS(id)
  n_phi <- NS(ns("phi")); n_inv <- NS(ns("phiinv")); n_ch <- NS(ns("choose"))
  n_mn <- NS(ns("minn"))
  tags$div(class = "quick-page",
    navset_underline(id = ns("tab"),
      nav_panel(quick_tab_title("Φ(x)", "probability from x"), value = "phi",
        calc_page(n_phi,
          tagList(num_input(n_phi("x"), "x", "1.96"), normal_param_inputs(n_phi), input_hint),
          note_ids = "normal", plot = FALSE,
          intro = "\\(\\Phi(x)\\) is the area under the standard normal distribution to the left of \\(x\\), i.e. \\(P(Z \\le x)\\). Chapter 4, and again in chapters 7–8 for the CLT, confidence intervals and tests.")
      ),
      nav_panel(quick_tab_title("Φ⁻¹(p)", "x from probability"), value = "phiinv",
        calc_page(n_inv,
          tagList(num_input(n_inv("p"), "p (the area to the left)", "0.975"), normal_param_inputs(n_inv), input_hint),
          note_ids = "normal", plot = FALSE,
          intro = "The other way round: know the area \\(p\\) to the left, and find \\(z\\). Used for quantiles and for critical values in chapter 8, e.g. 1.96.")
      ),
      nav_panel(quick_tab_title("(n k)", "binomialkoefficient"), value = "choose",
        calc_page(n_ch,
          tagList(layout_columns(col_widths = c(6, 6), num_input(n_ch("n"), "n", "10"), num_input(n_ch("k"), "k", "3")),
                  input_hint),
          note_ids = "binomial-koef", plot = FALSE,
          intro = "The number of ways to choose \\(k\\) out of \\(n\\) when the order does not matter. Chapter 2, and in chapter 3 in the binomial and hypergeometric distributions.")
      ),
      nav_panel(quick_tab_title("Smallest n", "first n that satisfies"), value = "minn",
        calc_page(n_mn,
          tagList(textInput(n_mn("expr"), "Expression in n", "1 - (5/6)^n"),
                  layout_columns(col_widths = c(5, 7),
                    selectInput(n_mn("rel"), "Must be", MIN_N_RELS),
                    num_input(n_mn("target"), "Limit", "1/2")),
                  tags$p(class = "input-hint",
                         "E.g. P(at least one six in n throws) = 1 - (5/6)^n ≥ 1/2, or exp(n*(exp(1) - 1)) > 100."),
                  input_hint),
          note_ids = character(), plot = FALSE,
          intro = "Find the smallest integer \\(n\\) so that an expression in \\(n\\) satisfies an inequality. Typically: how many trials are needed before the probability is large enough?")
      ),
      nav_panel(quick_tab_title("Distributions in R", "p, d, q and r"), value = "rfun", r_table_ui())
    )
  )
}

mod_quick_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    moduleServer("phi", function(input, output, session) {
      res <- reactive(safe_solve(solve_phi(parse_num(input$x, "x"),
        num_or(input$mu, 0, "μ"), num_or(input$sigma2, 1, "σ²")))) |> debounce(300)
      bind_result(output, res)
    })
    moduleServer("phiinv", function(input, output, session) {
      res <- reactive(safe_solve(solve_phi_inv(parse_num(input$p, "p"),
        num_or(input$mu, 0, "μ"), num_or(input$sigma2, 1, "σ²")))) |> debounce(300)
      bind_result(output, res)
    })
    moduleServer("choose", function(input, output, session) {
      res <- reactive(safe_solve(solve_komb("uordnet_uden",
        parse_int(input$n, "n", min = 0), parse_int(input$k, "k", min = 0)))) |> debounce(300)
      bind_result(output, res)
    })
    moduleServer("minn", function(input, output, session) {
      res <- reactive(safe_solve(solve_min_n(input$expr, input$rel, parse_num(input$target, "Limit")))) |> debounce(400)
      bind_result(output, res)
    })
  })
}

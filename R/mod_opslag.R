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
      num_input(ns("sigma2"), "σ² (varians)", "1")),
    tags$p(class = "input-hint", "Lad μ = 0 og σ² = 1 stå for standardnormalfordelingen Z. Andre værdier standardiseres automatisk.")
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
    tags$p(class = "page-intro", "R-funktionerne for kursets fordelinger, skrevet med parametrene fra [IPSR]. Første bogstav fortæller, hvad funktionen giver: p = CDF, d = PMF/PDF, q = fraktil, r = simulering."),
    tags$div(class = "table-wrap",
      tags$table(class = "rules r-table",
        tags$thead(tags$tr(tags$th("Fordeling"), tags$th("CDF  P(X ≤ x)"), tags$th("PMF/PDF"), tags$th("Fraktil"), tags$th("Simulering"))),
        tags$tbody(
          group("Diskrete", c("bernoulli", "binomial", "geometric", "pascal", "hypergeometric", "poisson")),
          group("Kontinuerte", c("uniform", "exponential", "normal", "gamma", "chisq", "t"))))),
    tags$h3("Bemærkninger"),
    tags$ul(class = "r-notes",
      tags$li(tags$b("* Geometric og Pascal: R tæller antal fiaskoer, [IPSR] tæller antal forsøg."),
              " Derfor trækkes 1 (eller m) fra x i p- og d-funktionen, og der lægges 1 (eller m) til i q- og r-funktionen. Alle beregnere i appen gør det automatisk."),
      tags$li(tags$code("x"), ": værdien du sætter ind. ", tags$code("q"), ": sandsynligheden i fraktilen. ", tags$code("N"), ": antal gentagelser ved simulering."),
      tags$li(tags$code("fg"), ": frihedsgrader. Det er bare parameteren, se fordelingens definition."),
      tags$li("Normal: R vil have spredningen σ, ikke variansen σ². Kender du σ², så skriv ", tags$code("sqrt(σ²)"), "."),
      tags$li("Gamma og Exponential bruger raten λ, som i [IPSR]. Skriv gerne ", tags$code("rate = λ"), " for at være sikker."),
      tags$li("Hypergeometric: b, r, k i [IPSR] svarer til R's m, n, k."),
      tags$li("Halesandsynlighed P(X > x): ", tags$code("1 - pnorm(x, μ, σ)"), " eller ", tags$code("pnorm(x, μ, σ, lower.tail = FALSE)"), "."))
  )
}

mod_quick_ui <- function(id) {
  ns <- NS(id)
  n_phi <- NS(ns("phi")); n_inv <- NS(ns("phiinv")); n_ch <- NS(ns("choose"))
  n_int <- NS(ns("integral")); n_mn <- NS(ns("minn"))
  tags$div(class = "quick-page",
    navset_underline(id = ns("tab"),
      nav_panel(quick_tab_title("Φ(x)", "sandsynlighed ud fra x"), value = "phi",
        calc_page(n_phi,
          tagList(num_input(n_phi("x"), "x", "1.96"), normal_param_inputs(n_phi), input_hint),
          note_ids = "normal", plot = FALSE,
          intro = "Φ(x) er arealet under standardnormalfordelingen til venstre for x, altså P(Z ≤ x). Kapitel 4, og igen i kapitel 7–8 ved CLT, konfidensintervaller og test.")
      ),
      nav_panel(quick_tab_title("Φ⁻¹(p)", "x ud fra sandsynlighed"), value = "phiinv",
        calc_page(n_inv,
          tagList(num_input(n_inv("p"), "p (arealet til venstre)", "0.975"), normal_param_inputs(n_inv), input_hint),
          note_ids = "normal", plot = FALSE,
          intro = "Den omvendte vej: kend arealet p til venstre, og find z. Bruges til fraktiler og til kritiske værdier i kapitel 8, fx 1,96.")
      ),
      nav_panel(quick_tab_title("(n k)", "binomialkoefficient"), value = "choose",
        calc_page(n_ch,
          tagList(layout_columns(col_widths = c(6, 6), num_input(n_ch("n"), "n", "10"), num_input(n_ch("k"), "k", "3")),
                  input_hint),
          note_ids = "binomial-koef", plot = FALSE,
          intro = "Antal måder at vælge k ud af n på, når rækkefølgen er ligegyldig. Kapitel 2, og i kapitel 3 i binomial- og hypergeometrisk fordeling.")
      ),
      nav_panel(quick_tab_title("∫ g(x) dx", "stamfunktion og integral"), value = "integral",
        calc_page(n_int,
          tagList(textInput(n_int("g"), "g(x)", "(x + 1)*log(x)"),
                  layout_columns(col_widths = c(6, 6), num_input(n_int("a"), "Fra a", "1"), num_input(n_int("b"), "Til b", "2")),
                  tags$p(class = "input-hint", "Lad a og b stå tomme for kun at få stamfunktionen. Grænser må være udtryk som pi/2, exp(1) og Inf."),
                  input_hint),
          note_ids = c("stamfunktioner", "delvis-integration"), plot = FALSE,
          intro = "Finder en stamfunktion med reglerne fra overblikket over integrationsregler (de 5 grundregler, (a)–(d), partiel integration og substitution) og viser hvert trin. Appen gør prøve ved at differentiere. Med grænser indsættes de, og værdien tjekkes numerisk.")
      ),
      nav_panel(quick_tab_title("Mindste n", "første n der opfylder"), value = "minn",
        calc_page(n_mn,
          tagList(textInput(n_mn("expr"), "Udtryk i n", "1 - (5/6)^n"),
                  layout_columns(col_widths = c(5, 7),
                    selectInput(n_mn("rel"), "Skal være", MIN_N_RELS),
                    num_input(n_mn("target"), "Grænse", "1/2")),
                  tags$p(class = "input-hint", "Fx P(mindst én sekser i n kast) = 1 - (5/6)^n ≥ 1/2, eller exp(n*(exp(1) - 1)) > 100."),
                  input_hint),
          note_ids = character(), plot = FALSE,
          intro = "Find det mindste heltal n, så et udtryk i n opfylder en ulighed. Typisk: hvor mange forsøg skal der til, før sandsynligheden er stor nok?")
      ),
      nav_panel(quick_tab_title("Fordelinger i R", "p, d, q og r"), value = "rfun", r_table_ui())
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
    moduleServer("integral", function(input, output, session) {
      res <- reactive(safe_solve(solve_integral(input$g, opt_num(input$a, "a"), opt_num(input$b, "b")))) |> debounce(400)
      bind_result(output, res)
    })
    moduleServer("minn", function(input, output, session) {
      res <- reactive(safe_solve(solve_min_n(input$expr, input$rel, parse_num(input$target, "Grænse")))) |> debounce(400)
      bind_result(output, res)
    })
  })
}

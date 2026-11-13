# Værktøjer → Integraler: enkelt- og dobbeltintegraler med plot ---------------------------------
mod_integ_ui <- function(id) {
  ns <- NS(id)
  dydx <- sprintf("input['%s'] == 'double' && input['%s'] == 'dydx'", ns("kind"), ns("order"))
  dxdy <- sprintf("input['%s'] == 'double' && input['%s'] == 'dxdy'", ns("kind"), ns("order"))
  calc_page(ns,
    tagList(
      radioButtons(ns("kind"), "Integral", c(
        "Enkelt: ∫ f(x) dx (stamfunktion eller areal)" = "single",
        "Dobbelt: ∬ f(x, y) dA over D (rumfang)" = "double"), selected = "double"),
      conditionalPanel(sprintf("input['%s'] == 'single'", ns("kind")),
        textInput(ns("g"), "f(x) =", "x*sin(x)"),
        layout_columns(col_widths = c(6, 6), num_input(ns("a1"), "x fra a =", "0"), num_input(ns("b1"), "til b =", "pi/2")),
        tags$p(class = "input-hint", "Lad a og b stå tomme for kun at få stamfunktionen. Grænser må være udtryk som pi/2, exp(1) og Inf.")),
      conditionalPanel(sprintf("input['%s'] == 'double'", ns("kind")),
        textInput(ns("f2"), "f(x, y) =", "x^2*y^2"),
        radioButtons(ns("order"), "Rækkefølge", c("dy dx (x yderst)" = "dydx", "dx dy (y yderst)" = "dxdy"), inline = TRUE)),
      conditionalPanel(dydx,
        layout_columns(col_widths = c(6, 6), num_input(ns("xa"), "x fra a =", "-1"), num_input(ns("xb"), "til b =", "1")),
        layout_columns(col_widths = c(6, 6), textInput(ns("ylo"), "y fra φ(x) =", "x^2"), textInput(ns("yhi"), "til ψ(x) =", "1"))),
      conditionalPanel(dxdy,
        layout_columns(col_widths = c(6, 6), num_input(ns("yc"), "y fra c =", "0"), num_input(ns("yd"), "til d =", "1")),
        layout_columns(col_widths = c(6, 6), textInput(ns("xlo"), "x fra u(y) =", "-sqrt(y)"), textInput(ns("xhi"), "til v(y) =", "sqrt(y)"))),
      conditionalPanel(sprintf("input['%s'] == 'double'", ns("kind")),
        tags$p(class = "input-hint", "Uendelig: skriv Inf. Grænserne i det indre integral må afhænge af den ydre variabel, fx 0 til x."),
        input_section("Plot", hint = "efter \"Tegn plot\"",
          sliderInput(ns("theta"), "Drej grafen (vinkel)", min = -180, max = 180, value = -35, step = 5, ticks = FALSE),
          sliderInput(ns("phi"), "Hæld grafen (set oppefra)", min = 0, max = 90, value = 25, step = 5, ticks = FALSE))),
      input_hint
    ),
    note_ids = c("dobbeltintegral", "stamfunktioner", "delvis-integration"),
    intro = "Alt om integration samlet: stamfunktion med reglerne fra overblikket over integrationsregler, areal under en graf og rumfang under en flade over et område D som på Kiderlens slides. Med mellemregninger og plot."
  )
}

mod_integ_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive({
      safe_solve({
        if (input$kind == "single") {
          solve_single_integral(input$g, input$a1, input$b1)
        } else if (input$order == "dydx") {
          solve_double_integral(input$f2, "dydx", input$xa, input$xb, input$ylo, input$yhi)
        } else {
          solve_double_integral(input$f2, "dxdy", input$yc, input$yd, input$xlo, input$xhi)
        }
      })
    }) |> debounce(500)
    bind_result(output, res)

    # Plottet tegnes igen, når en skyder flyttes. Integralet regnes ikke om
    view <- reactive(list(theta = input$theta, phi = input$phi)) |> debounce(150)
    output$plot <- renderPlot({
      r <- res()
      req(!inherits(r, "calc_error"), is.function(r$plot))
      op <- par(mar = c(4, 4, 1, 1), family = "sans", col.axis = COL_MUTED, col.lab = COL_MARK, fg = COL_MUTED)
      on.exit(par(op))
      if (identical(names(formals(r$plot)), "view")) r$plot(view = view()) else r$plot()
    }, height = function() {
      r <- tryCatch(res(), error = function(e) NULL)
      h <- if (is.list(r)) r[["plot_height"]]
      if (is.null(h)) 300 else h
    }, res = 96)
  })
}

# Værktøjer → Tegn mængde: skitse af et område i planen ud fra uligheder ------------------------
mod_draw_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Mængden",
        textInput(ns("D"), "D: uligheder i x og y", "0 <= y <= x <= 1"),
        textInput(ns("A"), "A (valgfri), fx hændelsen", "y <= 2*x^2"),
        tags$p(class = "input-hint", "Skriv som på eksamen, fx 0 <= x <= 1, x^2 <= y <= 1 eller x^2 + y^2 <= 1. Komma betyder og. Lad A stå tom for kun at tegne D."),
        radioButtons(ns("kind"), "x og y er", c("reelle tal (et område)" = "real", "hele tal (punkter, fx et tilfældigt punkt fra C)" = "int"))),
      conditionalPanel(sprintf("input['%s'] == 'real'", ns("kind")),
        input_section("Tegningen", open = TRUE, hint = "vinduet",
          layout_columns(col_widths = c(6, 6),
            textInput(ns("xl"), "x fra, til", "", placeholder = "fx -1, 2"),
            textInput(ns("yl"), "y fra, til", "", placeholder = "fx 0, 3")),
          tags$p(class = "input-hint", "Tomt: vinduet vælges ud fra mængden."))),
      input_hint
    ),
    note_ids = c("omraade", "dobbeltintegral"), plot_open = TRUE,
    intro = "Tegner en mængde i planen ud fra uligheder, fx integrationsområdet til \\(P(Y \\le 2X^2)\\), eller punkterne i en mængde af heltal. Viser randkurverne, hjørnerne, grænserne i begge rækkefølger og arealet (eller punkterne og værdierne af \\(x\\) og \\(y\\))."
  )
}

mod_draw_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve(solve_draw_region(input$D, input$A, input$xl, input$yl, integers = identical(input$kind, "int")))) |> debounce(500)
    bind_result(output, res)
  })
}

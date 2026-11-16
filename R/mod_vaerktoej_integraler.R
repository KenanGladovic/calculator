# Værktøjer → Integraler: enkelt- og dobbeltintegraler med plot ---------------------------------
mod_integ_ui <- function(id) {
  ns <- NS(id)
  dydx <- paste(cond_js(ns, "kind", "double"), "&&", cond_js(ns, "order", "dydx"))
  dxdy <- paste(cond_js(ns, "kind", "double"), "&&", cond_js(ns, "order", "dxdy"))
  calc_page(ns,
    tagList(
      radioButtons(ns("kind"), "Integral", c(
        "Single: ∫ f(x) dx (antiderivative or area)" = "single",
        "Double: ∬ f(x, y) dA over D (volume)" = "double"), selected = "double"),
      conditionalPanel(cond_js(ns, "kind", "single"),
        textInput(ns("g"), "f(x) =", "x*sin(x)"),
        layout_columns(col_widths = c(6, 6), num_input(ns("a1"), "x from a =", "0"),
                       num_input(ns("b1"), "to b =", "pi/2")),
        tags$p(class = "input-hint",
               "Leave a and b empty to get only the antiderivative. Limits may be expressions such as pi/2, exp(1) and Inf.")),
      conditionalPanel(cond_js(ns, "kind", "double"),
        textInput(ns("f2"), "f(x, y) =", "x^2*y^2"),
        radioButtons(ns("order"), "Order", c("dy dx (x outermost)" = "dydx", "dx dy (y outermost)" = "dxdy"),
                     inline = TRUE)),
      conditionalPanel(dydx,
        layout_columns(col_widths = c(6, 6), num_input(ns("xa"), "x from a =", "-1"),
                       num_input(ns("xb"), "to b =", "1")),
        layout_columns(col_widths = c(6, 6), textInput(ns("ylo"), "y from φ(x) =", "x^2"),
                       textInput(ns("yhi"), "til ψ(x) =", "1"))),
      conditionalPanel(dxdy,
        layout_columns(col_widths = c(6, 6), num_input(ns("yc"), "y from c =", "0"),
                       num_input(ns("yd"), "to d =", "1")),
        layout_columns(col_widths = c(6, 6), textInput(ns("xlo"), "x from u(y) =", "-sqrt(y)"),
                       textInput(ns("xhi"), "to v(y) =", "sqrt(y)"))),
      conditionalPanel(cond_js(ns, "kind", "double"),
        tags$p(class = "input-hint",
               "Infinity: write Inf. The limits of the inner integral may depend on the outer variable, e.g. 0 to x."),
        input_section("Plot", hint = "after \"Draw plot\"",
          sliderInput(ns("theta"), "Rotate the graph (angle)", min = -180, max = 180, value = -35, step = 5, ticks = FALSE),
          sliderInput(ns("phi"), "Tilt the graph (seen from above)", min = 0, max = 90, value = 25, step = 5, ticks = FALSE))),
      input_hint
    ),
    note_ids = c("dobbeltintegral", "stamfunktioner", "delvis-integration"),
    intro = "All about integration in one place: antiderivatives with the rules from the overview of integration rules, the area under a graph and the volume under a surface over a region D as on Kiderlen's slides. With steps and a plot."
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
    # Plottet tegnes igen, når en skyder flyttes. Integralet regnes ikke om
    view <- reactive(list(theta = input$theta, phi = input$phi)) |> debounce(150)
    bind_result(output, res, view = view)
  })
}

# Værktøjer → Tegn mængde: skitse af et område i planen ud fra uligheder ------------------------
mod_draw_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("The set",
        textInput(ns("D"), "D: inequalities in x and y", "0 <= y <= x <= 1"),
        textInput(ns("A"), "A (optional), e.g. the event", "y <= 2*x^2"),
        tags$p(class = "input-hint",
               "Write as in the exam, e.g. 0 <= x <= 1, x^2 <= y <= 1 or x^2 + y^2 <= 1. A comma means and. Leave A empty to draw only D."),
        radioButtons(ns("kind"), "x and y are",
                     c("real numbers (a region)" = "real", "integers (points, e.g. a random point from C)" = "int"))),
      conditionalPanel(cond_js(ns, "kind", "real"),
        input_section("The drawing", open = TRUE, hint = "vinduet",
          layout_columns(col_widths = c(6, 6),
            textInput(ns("xl"), "x from, to", "", placeholder = "e.g. -1, 2"),
            textInput(ns("yl"), "y from, to", "", placeholder = "e.g. 0, 3")),
          tags$p(class = "input-hint", "Empty: the window is chosen from the set."))),
      input_hint
    ),
    note_ids = c("omraade", "dobbeltintegral"), plot_open = TRUE,
    intro = "Draws a set in the plane from inequalities, e.g. the region of integration for \\(P(Y \\le 2X^2)\\), or the points of a set of integers. Shows the boundary curves, the corners, the limits in both orders and the area (or the points and the values of \\(x\\) and \\(y\\))."
  )
}

mod_draw_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve(solve_draw_region(input$D, input$A, input$xl, input$yl,
                                                 integers = identical(input$kind, "int")))) |> debounce(500)
    bind_result(output, res)
  })
}

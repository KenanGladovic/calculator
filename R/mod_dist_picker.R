# Vælg en fordeling med parametre (undermodul) -----------------------------------------
#
# Bruges af simulering, blandingsfordelinger og to uafhængige variable.
# dist_picker_server() returnerer en reaktiv værdi:
#   list(kind = "dist", dist = "poisson", P = list(lambda = 1))  eller
#   list(kind = "liste", x = c(...), p = c(...))  hvis egen liste er tilladt.
# Fejl i felterne kastes først, når værdien læses inde i safe_solve().

dist_picker_ui <- function(id, label = "Distribution", selected = "binomial", disc = TRUE, cont = TRUE,
                           allow_list = FALSE, list_x = "0, 1, 2", list_p = "1/4, 1/2, 1/4", var = "X") {
  ns <- NS(id)
  choices <- dist_choices(disc, cont)
  if (allow_list) choices <- c(list("Own" = c("Table: values and probabilities" = "liste")), choices)
  tagList(
    selectInput(ns("dist"), label, choices, selected = selected),
    conditionalPanel(cond_js(ns, "dist", "liste"),
      layout_columns(col_widths = c(6, 6),
        textInput(ns("lx"), tolower(var), list_x),
        textInput(ns("lp"), sprintf("P(%s = %s)", var, tolower(var)), list_p))),
    uiOutput(ns("params"))
  )
}

# letters = TRUE: parametrene må være bogstaver, fx λ eller 2*lambda, og så er værdien
# list(kind = "sym", dist, E = udtrykkene) (read_dist i R/motor_parametre.R). Kun sider, der selv slår det til.
# defaults: startværdier til parametrene for den fordeling, der er valgt fra start
dist_picker_server <- function(id, defaults = list(), selected = NULL, letters = FALSE) {
  moduleServer(id, function(input, output, session) {
    spec_with_defaults <- function(dist) {
      spec <- dist_spec(dist)
      if (!is.null(selected) && dist == selected && length(defaults)) {
        for (nm in names(defaults)) spec$params[[nm]]$default <- defaults[[nm]]
      }
      spec
    }
    output$params <- renderUI({
      req(input$dist)
      if (input$dist == "liste") return(NULL)
      spec <- spec_with_defaults(input$dist)
      n <- length(spec$params)
      tags$div(class = "picker-params",
        do.call(layout_columns, c(list(col_widths = if (n == 1) 12 else if (n == 2) c(6, 6) else c(4, 4, 4)),
                                  dist_param_inputs(session$ns, spec))))
    })
    reactive({
      req(input$dist)
      if (input$dist == "liste") {
        return(list(kind = "liste", x = parse_vec(input$lx, "Values"), p = parse_vec(input$lp, "Probabilities")))
      }
      spec <- spec_with_defaults(input$dist)
      read_dist(input$dist, read_dist_params(input, spec), letters, spec)
    })
  })
}

# Eksamensberegner – Introduktion til sandsynlighedsteori og statistik
#
# Start: åbn projektet i RStudio og tryk "Run App", eller kør
#   shiny::runApp(launch.browser = TRUE)
# Filerne i R/ indlæses automatisk af Shiny.

library(shiny)
library(bslib)

theme <- bs_theme(
  version = 5,
  bg = "#FBFCFE", fg = "#1D2330",
  primary = "#1F3A8A", secondary = "#5B6576", danger = "#C73E48",
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  code_font = font_collection("ui-monospace", "SFMono-Regular", "Consolas", "Menlo", "monospace"),
  "border-radius" = "3px", "navbar-bg" = "#FBFCFE"
)

head_tags <- tags$head(
  tags$link(rel = "stylesheet", href = "katex/katex.min.css"),
  tags$script(src = "katex/katex.min.js"),
  tags$script(src = "katex/auto-render.min.js"),
  tags$link(rel = "stylesheet", href = "app.css"),
  tags$script(src = "app.js")
)

ui <- page_navbar(
  title = "Eksamensberegner",
  id = "nav",
  theme = theme,
  header = head_tags,
  fillable = FALSE,
  nav_menu("1 Sandsynlighed",
    nav_panel("To hændelser", mod_two_events_ui("two"), value = "two"),
    nav_panel("Tre hændelser", mod_three_events_ui("three"), value = "three"),
    nav_panel("Total sandsynlighed og Bayes", mod_bayes_ui("bayes"), value = "bayes")
  ),
  nav_panel("2 Kombinatorik", mod_komb_ui("komb"), value = "komb"),
  nav_menu("3 Diskrete",
    nav_panel("Standardfordelinger", mod_disc_ui("disc"), value = "disc"),
    nav_panel("Egen fordeling", mod_custom_disc_ui("cdisc"), value = "cdisc")
  ),
  nav_menu("4 Kontinuerte",
    nav_panel("Standardfordelinger", mod_cont_ui("cont"), value = "cont"),
    nav_panel("Egen tæthed", mod_custom_cont_ui("ccont"), value = "ccont"),
    nav_panel("Transformation Y = g(X)", mod_transform_ui("trans"), value = "trans")
  ),
  nav_panel("Noter", mod_notes_ui("notes"), value = "notes"),
  nav_spacer(),
  nav_item(tags$div(class = "practice-toggle",
    checkboxInput("practice", "Øvetilstand: ét trin ad gangen", FALSE)))
)

server <- function(input, output, session) {
  mod_two_events_server("two")
  mod_three_events_server("three")
  mod_bayes_server("bayes")
  mod_komb_server("komb")
  mod_disc_server("disc")
  mod_custom_disc_server("cdisc")
  mod_cont_server("cont")
  mod_custom_cont_server("ccont")
  mod_transform_server("trans")
  mod_notes_server("notes")
}

shinyApp(ui, server)

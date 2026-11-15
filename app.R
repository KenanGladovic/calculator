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
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial",
                              "sans-serif"),
  code_font = font_collection("ui-monospace", "SFMono-Regular", "Consolas", "Menlo", "monospace"),
  "border-radius" = "4px", "navbar-bg" = "#FBFCFE"
)

head_tags <- tags$head(
  tags$link(rel = "stylesheet", href = "katex/katex.min.css"),
  tags$script(src = "katex/katex.min.js"),
  tags$script(src = "katex/auto-render.min.js"),
  tags$link(rel = "stylesheet", href = "app.css"),
  tags$script(src = "app.js")
)

# De gamle eksamenssæt som PDF (kun lokalt, ikke på GitHub), til linket på siden Eksamenssæt
if (dir.exists("EksamensætOpdelt")) addResourcePath("eksamenssaet", normalizePath("EksamensætOpdelt"))

# Menuen bygges ud fra registret i R/registry.R. Nye sider og kapitler tilføjes dér.
ui <- do.call(page_navbar, c(
  list(title = "Eksamensberegner", window_title = "Sandsynlighedsteori og statistik", id = "nav", theme = theme,
       header = head_tags, fillable = FALSE,
       nav_panel("Start", mod_guide_ui("guide"), value = "guide"),
       nav_menu("Pensum opgaver",
         nav_panel("Eksamenssæt", mod_eksamen_ui("eksamen"), value = "eksamen"),
         nav_panel("Ugesedler", mod_ugesedler_ui("ugesedler"), value = "ugesedler"))),
  registry_nav(),
  list(nav_panel("Noter", mod_notes_ui("notes"), value = "notes"),
       nav_spacer(),
       nav_item(tags$div(class = "practice-toggle",
         checkboxInput("practice", "Øvetilstand", FALSE))))
))

server <- function(input, output, session) {
  registry_servers()
  mod_eksamen_server("eksamen")
  mod_ugesedler_server("ugesedler")
  mod_notes_server("notes")
}

shinyApp(ui, server)

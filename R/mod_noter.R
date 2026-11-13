# Siden Noter: alle noteafsnit med søgning (indlæsningen ligger i R/notes.R) ----------------------

# Noter ------------------------------------------------------------------------------------
mod_notes_ui <- function(id) {
  ns <- NS(id)
  chapters <- unique(vapply(NOTES, `[[`, "", "chapter"))
  secs_in <- function(ch) Filter(function(s) s$chapter == ch, NOTES)
  # Venstre: søgning og indholdsfortegnelse. Højre: ét kapitel ad gangen.
  # Skift af kapitel og søgefilter styres i www/app.js.
  tags$div(class = "notes-layout", id = ns("all"),
    tags$aside(class = "notes-toc",
      textInput(ns("q"), NULL, placeholder = "Søg, fx varians, bayes eller pnorm", width = "100%"),
      uiOutput(ns("hits_info")),
      tags$nav(
        lapply(seq_along(chapters), function(i) {
          tags$div(class = "toc-chapter", `data-chapter` = i,
            tags$button(type = "button", class = "toc-chapter-link", `data-chapter` = i, chapters[i]),
            tags$ul(class = "toc-sections",
              lapply(secs_in(chapters[i]), function(s)
                tags$li(tags$a(href = "#", class = "toc-section", `data-note` = s$id, s$title))))
          )
        })
      )
    ),
    tags$div(class = "notes-content",
      lapply(seq_along(chapters), function(i) {
        tags$div(class = "note-chapter-block", `data-chapter` = i,
          tags$h2(chapters[i]),
          lapply(secs_in(chapters[i]), note_section_tag))
      })
    )
  )
}

mod_notes_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    q <- reactive(input$q) |> debounce(250)
    observe({
      hits <- names(search_notes(q() %||% ""))
      session$sendCustomMessage("filter-notes", list(container = session$ns("all"), ids = as.list(hits),
                                                     all = !nzchar(trimws(q() %||% ""))))
      output$hits_info <- renderUI(
        if (nzchar(trimws(q() %||% ""))) tags$p(class = "input-hint",
          if (length(hits)) sprintf("%d afsnit matcher.", length(hits)) else "Ingen afsnit matcher. Prøv et kortere ord.")
      )
    })
  })
}

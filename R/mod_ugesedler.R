# Ugesedler: opgaverne fra ugesedlerne 1–14, skrevet pænt med KaTeX, og hvordan de løses med værktøjet
#
# Opgaverne og vejledningen står i R/ugeseddel_vejledning.R (UGESEDDEL_VEJLEDNING). Vejledningen bruger de samme
# byggeklodser som siden Eksamenssæt (ex_del, ex_q og ex_guide_ui i R/mod_eksamen.R). Opgaver fra de gamle
# eksamenssæt vises som billede med vejledningen fra EKSAMEN_VEJLEDNING. "Ugens udfordring" er udeladt.

# Tre (eller to) cirkler med skraverede områder, som Venn-diagrammerne i [IPSR] 1.5.
# navne: cirklernes navne (øverst til venstre, øverst til højre, nederst). skraver: områderne som tegnstrenge med de
# navne, området ligger i, fx "AB" = i A og B, men ikke i C. tal: tekst i områderne, fx c(A = "0.2", ABC = "0.1")
UG_SVG_N <- new.env()
venn_svg <- function(navne, skraver = character(), tal = NULL) {
  UG_SVG_N$n <- (UG_SVG_N$n %||% 0) + 1
  id <- paste0("venn", UG_SVG_N$n)
  k <- length(navne)
  cx <- if (k == 2) c(105, 155) else c(100, 160, 130)
  cy <- if (k == 2) c(110, 110) else c(90, 90, 142)
  r <- 52
  circ <- function(i, fill) sprintf('<circle cx="%d" cy="%d" r="%d" fill="%s"/>', cx[i], cy[i], r, fill)
  defs <- paste0(
    vapply(seq_len(k), function(i) sprintf('<clipPath id="%s-c%d">%s</clipPath>', id, i, circ(i, "#000")), ""),
    vapply(seq_len(k), function(i) {
      sprintf('<mask id="%s-m%d"><rect width="260" height="220" fill="#fff"/>%s</mask>', id, i, circ(i, "#000"))
    }, ""), collapse = "")
  # Et område = inde i cirklerne i navnet og uden for de andre
  omraade <- function(s) {
    inde <- which(vapply(navne, function(nm) grepl(nm, s, fixed = TRUE), TRUE))
    svg <- '<rect width="260" height="220" fill="#BFCBEA"/>'
    for (i in inde) svg <- sprintf('<g clip-path="url(#%s-c%d)">%s</g>', id, i, svg)
    for (i in setdiff(seq_len(k), inde)) svg <- sprintf('<g mask="url(#%s-m%d)">%s</g>', id, i, svg)
    svg
  }
  # Hvor teksten i hvert område står (kun tre cirkler)
  pos <- list(`1` = c(78, 72), `2` = c(182, 72), `3` = c(130, 178), `12` = c(130, 64), `13` = c(98, 126),
              `23` = c(162, 126), `123` = c(130, 108))
  tekst <- vapply(names(tal), function(s) {
    inde <- which(vapply(navne, function(nm) grepl(nm, s, fixed = TRUE), TRUE))
    p <- pos[[paste(inde, collapse = "")]]
    sprintf('<text x="%d" y="%d" text-anchor="middle" dominant-baseline="middle" class="venn-num">%s</text>',
            p[1], p[2], tal[[s]])
  }, "")
  lab_pos <- if (k == 2) list(c(80, 180), c(180, 180)) else list(c(40, 60), c(220, 60), c(130, 212))
  labels <- vapply(seq_len(k), function(i) {
    sprintf('<text x="%d" y="%d" text-anchor="middle" class="venn-lab">%s</text>', lab_pos[[i]][1], lab_pos[[i]][2],
            navne[i])
  }, "")
  paste0('<svg class="venn" viewBox="0 0 260 220" role="img" aria-label="Venn diagram with ', paste(navne, collapse = ", "),
         '">', "<defs>", defs, "</defs>",
         '<rect x="1" y="1" width="258" height="218" fill="#fff" stroke="#5B6576"/>',
         paste(vapply(skraver, omraade, ""), collapse = ""),
         paste(vapply(seq_len(k), function(i) {
           sprintf('<circle cx="%d" cy="%d" r="%d" fill="none" stroke="#1F3A8A" stroke-width="2"/>', cx[i], cy[i], r)
         }, ""), collapse = ""),
         paste(tekst, collapse = ""), paste(labels, collapse = ""),
         '<text x="246" y="20" text-anchor="end" class="venn-lab">S</text></svg>')
}

# Opgavens tekst: afsnit (HTML med KaTeX) og evt. delspørgsmål a, b, c … En liste (<ul>) står uden <p> om sig
ug_tekst <- function(..., dele = NULL) {
  afsnit <- c(...)
  paste0(paste0(ifelse(grepl("^<ul", afsnit), afsnit, paste0("<p>", afsnit, "</p>")), collapse = ""),
         if (length(dele)) paste0('<ol type="a" class="ug-parts">', paste0("<li>", dele, "</li>", collapse = ""), "</ol>"))
}

# Valgmuligheder til opgavelisten, grupperet efter Del 1, Del 2 og afleveringsopgaven
ug_choices <- function(uge) {
  opg <- UGESEDDEL_VEJLEDNING[[uge]]$opgaver
  grp <- vapply(opg, function(o) if (isTRUE(o$aflevering)) "Afleveringsopgave" else paste("Del", o$del), "")
  lab <- vapply(opg, ug_label, "")
  ids <- as.character(seq_along(opg))
  out <- lapply(unique(grp), function(g) setNames(ids[grp == g], lab[grp == g]))
  setNames(out, unique(grp))
}

ug_label <- function(o) {
  g <- if (o$type == "eks") EKSAMEN_VEJLEDNING[[o$saet]][[o$opg]] else o
  hand <- if (isTRUE(g$haand)) " · by hand" else if (!is.null(g$graense)) " · partly by hand" else ""
  paste0(ug_kilde(o), if (!is.null(g$titel)) paste0(" · ", g$titel), hand)
}

ug_kilde <- function(o) {
  if (o$type != "eks") return(o$kilde)
  s <- ex_sets()
  paste0("Eksamen ", s$label[s$saet == o$saet], ", Opgave ", o$opg, o$spm %||% "")
}

mod_ugesedler_ui <- function(id) {
  ns <- NS(id)
  uger <- seq_along(UGESEDDEL_VEJLEDNING)
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(width = 330, open = "always",
      input_section("Ugeseddel",
        selectInput(ns("uge"), "Week", setNames(as.character(uger),
                    sprintf("Ugeseddel %d · %s", uger, vapply(UGESEDDEL_VEJLEDNING, `[[`, "", "titel")))),
        selectInput(ns("opg"), "Problem", NULL),
        layout_columns(col_widths = c(6, 6),
          actionButton(ns("prev"), "← Previous", class = "btn-sm btn-outline-primary w-100"),
          actionButton(ns("next"), "Next →", class = "btn-sm btn-outline-primary w-100"))),
      tags$p(class = "input-hint",
             "The problems are in the order the Ugeseddel gives them. Ugens udfordring is left out. Below each problem you can see which page of the tool solves it. \"Fill in the page for me\" opens the page and enters everything.")),
    tags$p(class = "page-intro",
           "Practise on the problems from the Ugesedler: choose a week and a problem. Try it yourself first, and use the guide when you get stuck."),
    uiOutput(ns("main"))
  )
}

mod_ugesedler_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$uge, updateSelectInput(session, "opg", choices = ug_choices(as.integer(input$uge))))
    step_problem <- function(dir) {
      n <- length(UGESEDDEL_VEJLEDNING[[as.integer(input$uge)]]$opgaver)
      i <- as.integer(input$opg) + dir
      if (!is.na(i) && i >= 1 && i <= n) updateSelectInput(session, "opg", selected = as.character(i))
    }
    observeEvent(input$prev, step_problem(-1))
    observeEvent(input$`next`, step_problem(1))

    output$main <- renderUI({
      req(nzchar(input$uge %||% ""), nzchar(input$opg %||% ""))
      uge <- as.integer(input$uge)
      # Lige efter et skift af uge kan opgavenummeret være fra den gamle uge: vent på den nye liste
      opgaver <- UGESEDDEL_VEJLEDNING[[uge]]$opgaver
      i <- as.integer(input$opg)
      req(!is.na(i), i <= length(opgaver))
      o <- opgaver[[i]]
      del <- if (isTRUE(o$aflevering)) "Afleveringsopgave" else paste("Del", o$del)
      # Ugesedlens egen bemærkning til opgaven (fx et hint) står lige under opgaven
      seddel <- if (!is.null(o$fra_seddel)) {
        tags$p(class = "ug-sheet-note", tags$strong("Ugeseddel:"), HTML(o$fra_seddel))
      }
      if (o$type == "eks") {
        s <- ex_sets()
        g <- EKSAMEN_VEJLEDNING[[o$saet]][[o$opg]]
        if (length(o$ekstra)) g$dele <- c(g$dele, o$ekstra)
        return(tags$div(class = "paper ex-paper",
          tags$h2(class = "ex-title", sprintf("Ugeseddel %d · %s", uge, ug_kilde(o)),
                  tags$span(class = "ex-topic", paste0(del, if (!is.null(g$titel)) paste0(" · ", g$titel)))),
          ex_image_ui(o$saet, o$opg, s$label[s$saet == o$saet]),
          seddel,
          ex_guide_ui(g)))
      }
      tags$div(class = "paper ex-paper",
        tags$h2(class = "ex-title", sprintf("Ugeseddel %d · %s", uge, o$kilde),
                tags$span(class = "ex-topic", paste(del, "·", o$titel))),
        tags$div(class = "ug-text", HTML(o$tekst)),
        seddel,
        ex_guide_ui(o))
    })
  })
}

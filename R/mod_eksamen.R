# Eksamenssæt: vælg et gammelt sæt og en opgave, se opgaven som i PDF'en og få vejledning i værktøjet
#
# Billederne af opgaverne ligger i www/opgaver/ (klippet ud af EksamensætOpdelt/, også på GitHub).
# Vejledningen for hver opgave står i R/eksamen_vejledning.R (EKSAMEN_VEJLEDNING). Feltnavnene i vejledningen
# hentes fra selve siderne, så de altid er de samme som dem, man ser.

EX_IMG_DIR <- file.path("www", "opgaver")
EX_PDF_DIR <- "EksamensætOpdelt"

# Sættene som data.frame(saet, termin, aar, label), sorteret efter tid
ex_sets <- function() {
  from_img <- if (file.exists(file.path(EX_IMG_DIR, "opgaver.csv"))) unique(utils::read.csv(file.path(EX_IMG_DIR, "opgaver.csv"))$saet)
  from_pdf <- if (dir.exists(EX_PDF_DIR)) sub("\\.pdf$", "", list.files(EX_PDF_DIR, pattern = "\\.pdf$"))
  s <- unique(c(names(EKSAMEN_VEJLEDNING), from_img, from_pdf))
  termin <- sub("_.*", "", s)
  y1 <- as.integer(sub("^[A-Za-z]+_(\\d{4}).*", "\\1", s))
  aar <- ifelse(termin == "Vinter", sprintf("%d/%02d", y1, (y1 + 1) %% 100),
                paste0(y1, ifelse(grepl("reeksamen", s), " (reeksamen)", "")))
  d <- data.frame(saet = s, termin = termin, aar = aar, label = paste(termin, aar), y = y1 + (termin == "Vinter") * 0.5)
  d[order(d$y), ]
}

# Opgavernes numre i et sæt: fra billederne, ellers fra vejledningen
ex_problems <- function(saet) {
  n <- integer()
  csv <- file.path(EX_IMG_DIR, "opgaver.csv")
  if (file.exists(csv)) {
    d <- utils::read.csv(csv)
    n <- d$opgave[d$saet == saet]
  }
  sort(unique(c(n, as.integer(names(EKSAMEN_VEJLEDNING[[saet]])))))
}

# Valgmuligheder til opgave-listen: "Opgave 8 · Simpel lineær regression"
ex_problem_choices <- function(saet) {
  n <- ex_problems(saet)
  titles <- vapply(n, function(k) {
    g <- EKSAMEN_VEJLEDNING[[saet]][[as.character(k)]]
    if (is.null(g)) return("")
    # Begrænsningen står også i listen, så man kan se den, før opgaven åbnes
    paste0(g$titel %||% "", if (isTRUE(g$haand)) " · by hand" else if (!is.null(g$graense)) " · partly by hand" else "")
  }, "")
  setNames(as.character(n), ifelse(nzchar(titles), sprintf("Opgave %d · %s", n, titles), sprintf("Opgave %d", n)))
}

# Feltnavne og valgmuligheder læses fra sidens HTML én gang pr. side
EX_UI_CACHE <- new.env()
ex_page_html <- function(page) {
  if (is.null(EX_UI_CACHE[[page]])) {
    p <- all_pages()[[page]]
    EX_UI_CACHE[[page]] <- if (is.null(p)) "" else as.character(p$ui(p$id))
  }
  EX_UI_CACHE[[page]]
}

html_text <- function(x) {
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&amp;", "&", gsub("&lt;", "<", gsub("&gt;", ">", gsub("&#39;", "'", gsub("&quot;", "\"", x)))))
  trimws(gsub("\\s+", " ", x))
}

# Feltets navn og den viste værdi (for valglister og radioknapper: valgets tekst)
ex_field <- function(page, id, value, felter) {
  html <- ex_page_html(page)
  full <- paste0(page, "-", id)
  rx <- function(p) regmatches(html, regexpr(p, html, perl = TRUE))
  lab <- rx(sprintf('<label[^>]*for="%s"[^>]*>.*?</label>', full))
  lab <- if (length(lab)) html_text(lab) else ""
  shown <- value
  sel <- rx(sprintf('(?s)<select[^>]*id="%s".*?</select>', full))
  if (length(sel)) {
    opt <- regmatches(sel, regexpr(sprintf('(?s)<option value="%s"[^>]*>.*?</option>', value), sel, perl = TRUE))
    if (length(opt)) shown <- html_text(opt)
  }
  radio <- rx(sprintf('(?s)<input[^>]*name="%s"[^>]*value="%s"[^>]*/>\\s*<span>.*?</span>', full, value))
  if (length(radio)) {
    shown <- html_text(sub(".*<span>", "", radio))
    grp <- rx(sprintf('(?s)<div[^>]*id="%s"[^>]*>\\s*<label[^>]*>.*?</label>', full))
    lab <- if (length(grp)) html_text(sub("(?s).*<label", "<label", grp, perl = TRUE)) else ""
  }
  # Valg uden eget feltnavn (fx radioknapper øverst i en sektion): brug sektionens titel
  if (!nzchar(lab)) {
    pos <- regexpr(sprintf('id="%s"', full), html, fixed = TRUE)
    if (pos > 0) {
      before <- substr(html, 1, pos)
      titles <- regmatches(before, gregexpr('input-section-title">[^<]*', before))[[1]]
      if (length(titles)) lab <- sub(".*>", "", titles[length(titles)])
    }
  }
  # Parametre til en fordeling (renderes først, når fordelingen er valgt): navnet står i fordelingens tabel
  if (!nzchar(lab) && grepl("par_", id, fixed = TRUE)) {
    pre <- sub("par_.*", "", id)
    nm <- sub(".*par_", "", id)
    dist <- felter[[paste0(pre, "dist")]] %||% felter[["xdist"]] %||% felter[["dist"]] %||% ""
    spec <- tryCatch(dist_spec(dist), error = function(e) NULL)
    lab <- spec$params[[nm]]$label %||% nm
  }
  if (!nzchar(lab) && grepl("^y_", id)) {
    lab <- Y_GIVEN_X[[felter[["ydist"]] %||% ""]]$params[[sub("^y_", "", id)]] %||% id
  }
  list(label = if (nzchar(lab)) lab else id, value = shown, choice = !identical(shown, value))
}

EX_QUESTIONS <- function(page) {
  switch(page, markov = MARKOV_QUESTIONS, regr = REGR_QUESTIONS, trans = TRANS_QUESTIONS, cdisc = CDISC_QUESTIONS,
         ccont = CCONT_QUESTIONS, twoindep = TWOINDEP_QUESTIONS, jpmf = JPMF_QUESTIONS, jpdf = JPDF_QUESTIONS, NULL)
}

# Sidens navn som "8 Inferens → Simpel lineær regression"
ex_page_name <- function(page) {
  for (pt in PARTS) for (ch in pt$chapters) for (p in ch$pages) {
    if (p$id == page) return(if (length(ch$pages) == 1) ch$menu else paste(ch$menu, "→", p$title))
  }
  for (p in TOOLS) if (p$id == page) return(paste("Tools →", p$title))
  if (page == "notes") return("Notes")
  page
}

# Opskriften til knappen "Fill in the page for me" (læses af app.js)
ex_fill_spec <- function(d) {
  page <- d$side
  rows <- NULL
  # En side med spørgsmålsrækker får altid rækkerne med (evt. ingen), så gamle spørgsmål fjernes
  if (length(d$spm) || !is.null(EX_QUESTIONS(page))) {
    rows <- list(container = paste0(page, "-questions"), add = paste0(page, "-qadd"), row = ".q-row",
                 items = lapply(d$spm, function(q) c(list(type = q$type, a = q$a %||% "", b = q$b %||% ""), if (!is.null(q[["c"]])) list(c = q[["c"]]))))
  } else if (length(d$fakta)) {
    rows <- list(container = paste0(page, "-facts"), add = paste0(page, "-add"), row = ".fact-row",
                 items = lapply(d$fakta, function(q) list(type = q$type, a = q$a %||% "", b = "")))
  }
  list(page = page, tab = d$fane, fields = lapply(names(d$felter), function(id) list(id = paste0(page, "-", id), value = as.character(d$felter[[id]]))),
       rows = rows)
}

# Én del af vejledningen (en side med felter og spørgsmål)
ex_del_ui <- function(d, k, n_dele) {
  page <- d$side
  rows <- lapply(names(d$felter), function(id) {
    f <- ex_field(page, id, as.character(d$felter[[id]]), d$felter)
    tags$tr(tags$td(f$label), tags$td(if (f$choice) tags$strong(f$value) else tags$code(f$value),
                                      if (id %in% d$eksempel) tags$span(class = "ex-example", "inserted value, not from the problem")))
  })
  qt_types <- EX_QUESTIONS(page)
  qrows <- lapply(d$spm, function(q) {
    t <- qt_types[[q$type]]
    parts <- c(if (!is.null(t$a) && nzchar(q$a %||% "")) sprintf("%s %s", t$a[1], q$a),
               if (!is.null(t$b) && nzchar(q$b %||% "")) sprintf("%s %s", t$b[1], q$b),
               if (!is.null(t[["c"]]) && nzchar(q[["c"]] %||% "")) sprintf("%s %s", t[["c"]][1], q[["c"]]))
    tags$li(tags$strong(t$label %||% q$type), if (length(parts)) tagList(": ", lapply(parts, function(p) tags$code(p))))
  })
  frows <- lapply(d$fakta, function(q) {
    nm <- names(TWO_FACTS)[TWO_FACTS == q$type]
    tags$li(tags$strong(nm), if (nzchar(q$a %||% "")) tagList(" = ", tags$code(q$a)))
  })
  spec <- jsonlite_lite(ex_fill_spec(d))
  tags$div(class = "ex-del",
    if (n_dele > 1) tags$h3(class = "ex-del-title", d$del %||% sprintf("Part %d", k)),
    tags$div(class = "ex-page-line",
      tags$span("Use the page", tags$strong(ex_page_name(page))),
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary", onclick = sprintf("exGoto('%s')", page), "Go to the page"),
      if (length(d$felter) || length(d$spm) || length(d$fakta))
        tags$button(type = "button", class = "btn btn-sm btn-primary", `data-spec` = spec, onclick = "exFill(this)",
                    "Fill in the page for me")),
    # Værktøjet regner med et tal i stedet for et bogstav fra opgaven: sig det, før felterne vises
    if (!is.null(d$indsat)) tags$p(class = "ex-limit", tags$strong("The tool inserts a value:"), HTML(d$indsat)),
    if (length(rows)) tags$div(class = "table-wrap",
      tags$table(class = "calc-table cells-left ex-fields", tags$thead(tags$tr(tags$th("Field"), tags$th("Type or choose"))),
                 tags$tbody(rows))),
    if (length(qrows)) tagList(tags$p(class = "ex-sub", "Add questions with \"+ Add question\":"), tags$ul(class = "ex-list", qrows)),
    if (length(frows)) tagList(tags$p(class = "ex-sub", "Facts (\"+ Add fact\"):"), tags$ul(class = "ex-list", frows)),
    if (!is.null(d$tip)) tags$p(class = "ex-tip", HTML(d$tip)),
    if (!is.null(d$svar)) tags$p(class = "ex-answer", tags$strong("Answer:"), HTML(d$svar))
  )
}

# Lille JSON-skriver (kun lister, navne og tekst), så der ikke skal bruges en ekstra pakke
jsonlite_lite <- function(x) {
  esc <- function(s) paste0('"', gsub("\n", "\\n", gsub('"', '\\"', gsub("\\", "\\\\", s, fixed = TRUE), fixed = TRUE), fixed = TRUE), '"')
  if (is.null(x)) return("null")
  if (is.list(x)) {
    if (!is.null(names(x)) && all(nzchar(names(x)))) {
      return(paste0("{", paste(vapply(names(x), function(n) paste0(esc(n), ":", jsonlite_lite(x[[n]])), ""), collapse = ","), "}"))
    }
    return(paste0("[", paste(vapply(x, jsonlite_lite, ""), collapse = ","), "]"))
  }
  if (is.character(x) && length(x) == 1) return(esc(x))
  if (is.numeric(x) && length(x) == 1) return(as.character(x))
  paste0("[", paste(vapply(as.list(x), jsonlite_lite, ""), collapse = ","), "]")
}

mod_eksamen_ui <- function(id) {
  ns <- NS(id)
  sets <- ex_sets()
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(width = 330, open = "always",
      input_section("Exam sets",
        radioButtons(ns("termin"), NULL, c("Vinter", "Sommer"), inline = TRUE),
        selectInput(ns("aar"), "Year", NULL),
        selectInput(ns("opg"), "Problem", NULL),
        layout_columns(col_widths = c(6, 6),
          actionButton(ns("prev"), "← Previous", class = "btn-sm btn-outline-primary w-100"),
          actionButton(ns("next"), "Next →", class = "btn-sm btn-outline-primary w-100"))),
      tags$p(class = "input-hint",
             "The problem is shown as it appears in the PDF. Below it you can see which page of the tool solves it, and what to type in the fields. \"Fill in the page for me\" opens the page and enters everything."),
      uiOutput(ns("pdf_link"))),
    tags$p(class = "page-intro",
           "Practise on the old exam sets: choose a set and a problem. Try it yourself first, and use the guide when you get stuck."),
    uiOutput(ns("main"))
  )
}

mod_eksamen_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    sets <- ex_sets()
    observeEvent(input$termin, {
      s <- sets[sets$termin == input$termin, ]
      updateSelectInput(session, "aar", choices = setNames(s$saet, s$aar), selected = tail(s$saet, 1))
    })
    observeEvent(input$aar, {
      req(nzchar(input$aar))
      updateSelectInput(session, "opg", choices = ex_problem_choices(input$aar))
    })
    step_problem <- function(dir) {
      ch <- ex_problem_choices(input$aar)
      i <- match(input$opg, ch) + dir
      if (!is.na(i) && i >= 1 && i <= length(ch)) updateSelectInput(session, "opg", selected = ch[i])
    }
    observeEvent(input$prev, step_problem(-1))
    observeEvent(input$`next`, step_problem(1))

    output$pdf_link <- renderUI({
      req(nzchar(input$aar %||% ""))
      if (!file.exists(file.path(EX_PDF_DIR, paste0(input$aar, ".pdf")))) return(NULL)
      tags$p(class = "input-hint", tags$a(href = paste0("eksamenssaet/", input$aar, ".pdf"), target = "_blank",
                                          "Open the whole set as PDF"))
    })

    output$main <- renderUI({
      req(nzchar(input$aar %||% ""), nzchar(input$opg %||% ""))
      saet <- input$aar; n <- input$opg
      lab <- sets$label[sets$saet == saet]
      g <- EKSAMEN_VEJLEDNING[[saet]][[n]]
      tags$div(class = "paper ex-paper",
        tags$h2(class = "ex-title", sprintf("%s · Opgave %s", lab, n), if (!is.null(g$titel)) tags$span(class = "ex-topic", g$titel)),
        ex_image_ui(saet, n, lab),
        ex_guide_ui(g)
      )
    })
  })
}

# Opgaven som billede fra PDF'en. Bruges også af siden Ugesedler
ex_image_ui <- function(saet, n, lab) {
  img <- paste0(saet, "_", n, ".png")
  if (file.exists(file.path(EX_IMG_DIR, img))) {
    tags$img(src = paste0("opgaver/", img), class = "ex-img", alt = sprintf("Opgave %s from %s", n, lab))
  } else {
    # Billedet mangler, fx online uden opgavebilleder (MED_OPGAVEBILLEDER i tools/deploy_shinyapps.R)
    tags$p(class = "ex-tip", tags$strong("The problem text is not shown here."),
           sprintf("Find Opgave %s in the exam set %s on Brightspace (Gamle eksamensopgaver). The guide is below.",
                   n, lab))
  }
}

# Vejledningen til én opgave: begrænsning, delene og en note. Bruges også af siden Ugesedler
ex_guide_ui <- function(g) {
  dele <- g$dele %||% list()
  tagList(
    tags$h3(class = "steps-title", "How to solve it with the tool"),
    if (isTRUE(g$haand) || !is.null(g$graense)) {
      tags$p(class = "ex-limit",
             tags$strong(if (isTRUE(g$haand)) "Cannot be solved with the tool." else "Partly by hand."),
             HTML(g$graense %||% ""))
    },
    if (!length(dele)) {
      if (!isTRUE(g$haand)) tags$p(class = "ex-tip", "There is no guide for this problem yet.")
    } else {
      lapply(seq_along(dele), function(k) ex_del_ui(dele[[k]], k, length(dele)))
    },
    if (!is.null(g$note)) tags$div(class = "ex-tip", HTML(g$note)),
    if (!is.null(g$svar)) tags$p(class = "ex-answer", tags$strong("Answer:"), HTML(g$svar))
  )
}

# Startsiden ---------------------------------------------------------------------------------
#
# Opgavetyperne ligger i R/registry.R. Forsiden viser søgning + ét kort pr. kapitel, så den
# ikke vokser i længden, når nye kapitler kommer til. Vejledningen ligger i egne faner.

# Inputregler samlet ét sted, så de ikke skal gentages på hver side
INPUT_RULES <- list(
  c("Fractions and expressions", "1/3   0.2^2   choose(5,2)/32   exp(-2)   pi/2", "Every number field evaluates the expression."),
  c("Decimal comma", "0,25", "Works in fields with a single number. In lists: use semicolons, e.g. 0,5; 0,25; 0,25."),
  c("Lists", "1, 2, 3   1:6", "Separate with commas. 1:6 means 1, 2, …, 6."),
  c("Infinity", "Inf   -Inf", "E.g. a PDF from 0 to Inf."),
  c("Multiplication", "2*x   c*x^2", "Always write *. 2x does not work."),
  c("Powers", "0.2^(-2*x)   x^(1/3)   exp(-3*x)",
    "Put brackets around the whole exponent. 0.2^-2*x means (0.2^-2)·x = 25x, not 0.2^(−2x). Likewise x^1/3 = x/3."),
  c("e and exp", "exp(-4*x)   4*exp(-4*x)   exp(1)",
    "e^(…) is written exp(…), with the exponent inside the brackets. exp^(-4*x) and e^(-4*x) do not work. The number e is exp(1)."),
  c("Functions", "sqrt exp log abs sin cos choose factorial", "log is the natural logarithm (ln)."),
  c("Conditions", "x > 1/2   x >= 3 & x <= 5   x == 1 | x == 4   x %% 2 == 0",
    "& is and, | is or, == is equal to, %% 2 == 0 is an even number."),
  c("Parameters", "lambda = 2, alpha = 3",
    "Under Continuous variable with given PDF and Transformation: parameters as names with a test value."),
  c("Optional fields", "", "Leave the field empty to skip it.")
)

HOWTO <- list(
  c("The answer",
    "The main answer is at the top, large and double underlined. Exact fractions are shown before the decimal number. Other answers (e.g. E and Var) are below."),
  c("Steps", "One step per line: formula, numbers inserted, result. Written so they can be copied by hand."),
  c("Plot", "Press \"Draw plot\" for the PMF/PDF and CDF with an explanation below. The plot is only computed when it is shown."),
  c("Table and R code",
    "Below the plot: a table and R code that gives the same result. \"Copy\" copies the code, e.g. for the statistics lab."),
  c("Formulas", "At the bottom of each page: the relevant definitions from the notes. All notes can be searched under Notes."),
  c("Practice mode", "Switch it on in the top right corner of the result. Then one step is shown at a time, and the answer is hidden until all steps are shown. It applies to all pages."),
  c("Errors", "If it says \"Check input:\", the text explains what is wrong and how to fix it.")
)

# Små ikoner som inline SVG (virker offline). Streg i currentColor, så de følger tekstfarven.
svg_icon <- function(paths, size = 24) {
  HTML(sprintf('<svg class="icon" width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">%s</svg>',
               size, size, paths))
}

ICONS <- list(
  "1" = '<rect x="3.5" y="3.5" width="17" height="17" rx="3"/><circle cx="8.5" cy="8.5" r="1.2" fill="currentColor"/><circle cx="12" cy="12" r="1.2" fill="currentColor"/><circle cx="15.5" cy="15.5" r="1.2" fill="currentColor"/>',
  "2" = '<path d="M12 3v5M12 8l-6 6M12 8l6 6M6 14l-3 6M6 14l3 6M18 14l-3 6M18 14l3 6"/>',
  "3" = '<path d="M4 20h16"/><path d="M7 20v-7M12 20V6M17 20v-10" stroke-width="3"/>',
  "4" = '<path d="M3 19c5 0 5-14 9-14s4 14 9 14"/><path d="M3 20.5h18"/>',
  "5" = '<rect x="3.5" y="4.5" width="17" height="15" rx="2"/><path d="M3.5 9.5h17M9.5 4.5v15"/>',
  "6" = '<path d="M17 5H7l6 7-6 7h10"/>',
  "7" = '<path d="M4 6l8 6-8 6M12 12h8"/><circle cx="20" cy="12" r="1.2" fill="currentColor"/>',
  "8" = '<path d="M4 12h16M4 9v6M20 9v6"/><circle cx="12" cy="12" r="2" fill="currentColor"/>',
  "11.2" = '<circle cx="6.5" cy="7.5" r="3"/><circle cx="17.5" cy="7.5" r="3"/><circle cx="12" cy="18" r="3"/><path d="M9.5 7.5h5M16 10.2l-2.6 5M10.6 15.2L8 10.2"/>',
  eksamen = '<path d="M7 3.5h7l4 4v13H7a1.5 1.5 0 0 1-1.5-1.5V5A1.5 1.5 0 0 1 7 3.5z"/><path d="M14 3.5v4h4M9 13l2 2 4-4"/>',
  ugesedler = '<rect x="4" y="5" width="16" height="15" rx="2"/><path d="M4 9.5h16M8.5 3v4M15.5 3v4M8 13.5h3M8 16.5h6"/>',
  sim = '<path d="M20 12a8 8 0 1 1-2.3-5.6"/><path d="M20 4v5h-5"/>',
  quick = '<circle cx="11" cy="11" r="6.5"/><path d="M20 20l-4.4-4.4"/>',
  notes = '<path d="M6 3.5h11.5a1.5 1.5 0 0 1 1.5 1.5v15.5H7.5A2.5 2.5 0 0 1 5 18V4.5a1 1 0 0 1 1-1z"/><path d="M5 18a2.5 2.5 0 0 1 2.5-2.5H19M9 8h6"/>'
)

icon_for <- function(key) if (is.null(ICONS[[key]])) NULL else tags$span(class = "chap-icon", svg_icon(ICONS[[key]]))

# Link til en side (og evt. en underfane) med samme klik-logik overalt på forsiden
goto_link <- function(id, ..., tab = NULL, class = "guide-link") {
  tags$a(href = "#", class = class, `data-goto` = id, `data-tab` = tab, ...)
}

# Ét søgeresultat: opgaveformuleringen og hvor den løses
# extra: ord der også skal kunne søges på (fx kapitlets titel), men ikke vises
result_item <- function(q, where, id = NULL, tab = NULL, planned = FALSE, extra = "") {
  txt <- tolower(paste(q, where, extra))
  tags$li(class = paste("start-result", if (planned) "planned"), `data-search` = txt, hidden = NA,
    if (planned) tags$div(class = "guide-static", tags$span(class = "guide-q", q), tags$span(class = "guide-to", where))
    else goto_link(id, tab = tab, tags$span(class = "guide-q", q), tags$span(class = "guide-to", paste("→", where))))
}

start_results <- function() {
  items <- list()
  for (pt in PARTS) for (ch in pt$chapters) {
    for (p in ch$pages) for (t in p$types) {
      where <- paste0(sprintf("Ch. %s · %s", ch$nr, p$title), if (!is.null(t$hint)) paste(" →", t$hint) else "")
      items <- c(items, list(result_item(t$q, where, p$id, t$tab, extra = paste(ch$title, t$keys %||% ""))))
    }
    for (pl in ch$planned) {
      items <- c(items, list(result_item(pl, sprintf("Ch. %s · %s · coming", ch$nr, ch$title), planned = TRUE)))
    }
  }
  for (p in TOOLS) for (t in p$types) {
    where <- paste0(p$title, if (!is.null(t$hint)) paste(" →", t$hint) else "")
    items <- c(items, list(result_item(t$q, where, p$id, t$tab)))
  }
  items <- c(items, list(
    result_item("Old exam sets: see the problem and how to solve it with the tool", "Course problems · Exam sets",
                "eksamen", extra = "exam exam problem problems practice eksamen eksamenssæt"),
    result_item("The problems from Ugeseddel 1–14, and how to solve them with the tool", "Course problems · Ugesedler",
                "ugesedler", extra = "ugeseddel weekly sheet exercise assignment practice øvelse afleveringsopgave")))
  tags$ul(class = "start-results", items)
}

# Informationsboksen om Pensum opgaver (Kenan, 16.11.2026). Skrevet til medstuderende, der kender kurset og opgaverne
practice_info_box <- function() {
  kol <- function(ikon, side, titel, link) {
    tags$div(class = "pi-col",
      tags$div(class = "chap-head", icon_for(ikon),
        tags$div(class = "chap-head-text",
          tags$h3(class = "chap-title", goto_link(side, titel, class = "chap-title-link")))),
      goto_link(side, link, class = "chap-link"))
  }
  tags$section(class = "pi-box",
    tags$h2(class = "pi-title", "Find all previous problems from 'Ugesedler' and exam sets"),
    tags$div(class = "pi-cols",
      kol("eksamen", "eksamen", "Exam sets", "Open Exam sets"),
      kol("ugesedler", "ugesedler", "Ugesedler", "Open Ugesedler")),
    tags$p(class = "pi-lead",
           "Under each problem you can see how to enter the input for that type of problem, and which page solves it. \"Fill in the page for me\" enters everything for you."))
}

chapter_card <- function(ch) {
  ready <- length(ch$pages) > 0
  # Ét kapitel med kun én side: titlen er selv linket, så siden ikke står to gange
  single <- length(ch$pages) == 1
  tags$section(class = paste("chap-card", if (!ready) "planned"),
    tags$div(class = "chap-head",
      icon_for(ch$nr),
      tags$div(class = "chap-head-text",
        tags$span(class = "chap-nr", paste("Ch.", ch$nr)),
        tags$h3(class = "chap-title",
                if (single) goto_link(ch$pages[[1]]$id, ch$title, class = "chap-title-link") else ch$title)),
      if (!ready) tags$span(class = "chap-status", "coming")),
    tags$p(class = "chap-about", ch$about),
    if (single) NULL else if (ready) {
      tags$ul(class = "chap-pages",
              lapply(ch$pages, function(p) tags$li(goto_link(p$id, p$title, class = "chap-link"))))
    } else {
      n <- length(ch$planned)
      tags$ul(class = "chap-planned",
        lapply(ch$planned[seq_len(min(3, n))], tags$li),
        if (n > 3) tags$li(class = "chap-more", sprintf("and %d more", n - 3)))
    }
  )
}

mod_guide_ui <- function(id) {
  ns <- NS(id)
  find <- tags$div(class = "start-find",
    tags$div(class = "start-hero",
      online_banner(),
      tags$h1("What does the problem ask?"),
      tags$label(class = "start-search", `for` = ns("q"),
        tags$span(class = "start-search-icon", svg_icon(ICONS$quick, 22)),
        tags$input(id = ns("q"), type = "search", class = "start-search-input", autocomplete = "off",
                   placeholder = "Type e.g. conditional, median, dice, transformation or simulate",
                   `aria-label` = "Search for a problem type")),
      tags$p(class = "input-hint", "Enter opens the first match. Or choose a chapter below.")),
    start_results(),
    tags$p(class = "start-empty", hidden = NA,
           "No problem types match. Try a shorter word, or clear the field to see the chapters."),
    tags$div(class = "chapter-area",
      practice_info_box(),
      lapply(PARTS, function(pt) tags$div(class = "part",
        tags$h2(class = "part-title", pt$title),
        tags$div(class = "chap-grid", lapply(pt$chapters, chapter_card)))),
      tags$div(class = "part",
        tags$h2(class = "part-title", "Tools and notes"),
        tags$div(class = "chap-grid",
          lapply(TOOLS, function(p) tags$section(class = "chap-card",
            tags$div(class = "chap-head", icon_for(p$id),
              tags$div(class = "chap-head-text",
                       tags$h3(class = "chap-title", goto_link(p$id, p$title, class = "chap-title-link")))),
            tags$p(class = "chap-about", p$types[[1]]$q))),
          tags$section(class = "chap-card",
            tags$div(class = "chap-head", icon_for("notes"),
              tags$div(class = "chap-head-text",
                       tags$h3(class = "chap-title", goto_link("notes", "Notes", class = "chap-title-link")))),
            tags$p(class = "chap-about", "Definitions, formulas and R overviews from all chapters, with search.")))))
  )
  tags$div(class = "start-page",
    navset_underline(id = ns("tab"),
      nav_panel("Find a calculator", find, value = "find"),
      nav_panel("How to enter input", tags$div(class = "start-help", howto_input()), value = "input"),
      nav_panel("How to read the result", tags$div(class = "start-help", howto_read()), value = "read")
    )
  )
}

# Kun på onlineudgaven (shinyapps.io): bjælke med link til koden på GitHub. Lokalt (eksamen) er den skjult.
# Browseren afgør det med det samme ud fra adressen, så bjælken ikke først kommer, når serveren har svaret.
GITHUB_URL <- "https://github.com/KenanGladovic/calculator"

online_banner <- function() {
  tagList(
    tags$div(id = "online-banner", class = "online-banner", hidden = NA, role = "note",
      tags$strong("This is the online version."),
      " For the offline version, ",
      tags$a(href = GITHUB_URL, target = "_blank", rel = "noopener", "download it from GitHub"),
      " and run it locally in R."),
    tags$script(HTML(
      "if (/\\.shinyapps\\.io$/.test(location.hostname)) document.getElementById('online-banner').hidden = false;")))
}

howto_input <- function() {
  tagList(
    tags$p(class = "page-intro",
           "All number fields are text fields, so you can type fractions and expressions. These rules apply on every page."),
    tags$table(class = "rules",
      tags$thead(tags$tr(tags$th("What"), tags$th("Example"), tags$th("Note"))),
      tags$tbody(lapply(INPUT_RULES, function(r) {
        ex <- trimws(strsplit(r[2], "   ", fixed = TRUE)[[1]])
        tags$tr(tags$td(class = "rules-what", r[1]),
                tags$td(tags$span(class = "rules-ex", lapply(ex[nzchar(ex)], tags$code))),
                tags$td(r[3]))
      })))
  )
}

howto_read <- function() {
  tagList(
    tags$p(class = "page-intro",
           "All pages are built the same way: input on the left, the result on the paper on the right, in the order you need it."),
    tags$div(class = "howto", lapply(HOWTO, function(h) tags$div(tags$h3(h[1]), tags$p(h[2]))))
  )
}

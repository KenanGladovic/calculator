# Nye sider: udfaldsrum, blanding, to uafhængige variable, simulering og opgavetyper ---

# Endeligt udfaldsrum ---------------------------------------------------------------------
mod_space_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Forsøget",
        textInput(ns("outcomes"), "Udfald i ét forsøg", "1:6"),
        num_input(ns("n"), "Antal forsøg (1–6)", "2"),
        textInput(ns("probs"), "Sandsynligheder for udfaldene (valgfrit)", "", placeholder = "tom = lige sandsynlige"),
        tags$p(class = "input-hint", "Terning: 1:6. Mønt: 0, 1 (0 = plat, 1 = krone). Skævt: skriv sandsynlighederne i samme rækkefølge.")
      ),
      input_section("Hændelser",
        textInput(ns("A"), "A", "x1 %% 2 == 0"),
        textInput(ns("B"), "B (valgfri)", "s >= 10"),
        textInput(ns("C"), "C: betinget uafhængighed givet C (valgfri)", "", placeholder = "fx x1 == x2"),
        tags$p(class = "input-hint", HTML("Brug <b>x1, x2, …</b> for hvert forsøg og <b>s</b> for summen. Eksempler: x1 %% 2 == 0 (første er lige), s >= 10 (summen), x1 == x2 (ens øjne), pmax(x1, x2) == 6 (største er 6)."))
      )
    ),
    note_ids = c("modeller", "betinget", "uafhaengighed", "betinget-uafh"), plot = FALSE,
    intro = "Til opgaver med terninger, mønter og lignende. Udfaldsrummet laves automatisk, og hændelser skrives som betingelser. Svarene gives som brøker \\(|A|/|\\Omega|\\)."
  )
}

mod_space_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    res <- reactive(safe_solve({
      pr <- if (nzchar(trimws(input$probs))) parse_vec(input$probs, "Sandsynligheder") else NULL
      solve_sample_space(parse_vec(input$outcomes, "Udfald"), parse_int(input$n, "Antal forsøg", 1), pr,
                         input$A, input$B, input$C)
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# Total sandsynlighed og Bayes med fordelinger ------------------------------------------------
# Bogens ord: klassedeling B_1, …, B_k, fordelingen af X givet B_i, observeret hændelse A.
MIX_DEFAULTS <- list(
  list(name = "Krone", w = "1/2", dist = "uniform", P = list(a = "0", b = "5")),
  list(name = "Plat", w = "1/2", dist = "uniform", P = list(a = "0", b = "10")),
  list(name = "Tredje", w = "0", dist = "uniform", P = list(a = "0", b = "1")),
  list(name = "Fjerde", w = "0", dist = "uniform", P = list(a = "0", b = "1"))
)

mod_mix_ui <- function(id) {
  ns <- NS(id)
  comp <- function(i) {
    d <- MIX_DEFAULTS[[i]]
    tags$div(class = "mix-comp",
      tags$div(class = "mix-comp-head", sprintf("Hændelse B%s", c("₁", "₂", "₃", "₄")[i])),
      layout_columns(col_widths = c(7, 5),
        textInput(ns(paste0("name", i)), "Navn", d$name),
        num_input(ns(paste0("w", i)), sprintf("P(B%s)", c("₁", "₂", "₃", "₄")[i]), d$w)),
      dist_picker_ui(ns(paste0("d", i)), sprintf("Fordeling af X givet B%s", c("₁", "₂", "₃", "₄")[i]), selected = d$dist))
  }
  calc_page(ns,
    tagList(
      input_section("Klassedeling B₁, B₂, …",
        radioButtons(ns("k"), "Antal hændelser", c("2" = 2, "3" = 3, "4" = 4), inline = TRUE),
        comp(1), comp(2),
        conditionalPanel(sprintf("input['%s'] >= 3", ns("k")), comp(3)),
        conditionalPanel(sprintf("input['%s'] >= 4", ns("k")), comp(4))
      ),
      input_section("Observeret hændelse A: X ligger mellem",
        layout_columns(col_widths = c(6, 6), num_input(ns("a"), "fra", "4"), num_input(ns("b"), "til", "7")),
        tags$p(class = "input-hint", "A = {fra ≤ X ≤ til}, fx at målingen blev mellem 4 og 7. Det er ikke fordelingens parametre. Én bestemt værdi (diskret X): skriv samme tal i begge. Ingen grænse: Inf eller -Inf.")
      ),
      input_hint
    ),
    note_ids = c("total", "bayes"), plot = FALSE,
    intro = "Eksempel: kast en mønt. Krone giver \\(X \\sim \\text{Uniform}(0, 5)\\), plat giver \\(X \\sim \\text{Uniform}(0, 10)\\). Du ser, at \\(X\\) blev mellem 4 og 7. Hvad er \\(P(\\text{krone} \\mid 4 \\le X \\le 7)\\)? Siden finder \\(P(A \\mid B_i)\\) fra hver fordeling, \\(P(A)\\) med loven om total sandsynlighed og P(Bᵢ | A) med Bayes."
  )
}

mod_mix_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    picks <- lapply(1:4, function(i) {
      d <- MIX_DEFAULTS[[i]]
      dist_picker_server(paste0("d", i), defaults = d$P, selected = d$dist)
    })
    res <- reactive(safe_solve({
      req(input$k)
      k <- as.integer(input$k)
      comps <- lapply(seq_len(k), function(i) picks[[i]]())
      solve_mixture(vapply(seq_len(k), function(i) { nm <- trimws(input[[paste0("name", i)]]); if (nzchar(nm)) nm else paste0("B", i) }, ""),
                    vapply(seq_len(k), function(i) parse_prob(input[[paste0("w", i)]], sprintf("Sandsynlighed %d", i)), 0),
                    vapply(comps, `[[`, "", "dist"), lapply(comps, `[[`, "P"),
                    parse_num(input$a, "a"), parse_num(input$b, "b"))
    })) |> debounce(400)
    bind_result(output, res)
  })
}

# To uafhængige variable --------------------------------------------------------------------
mod_twoindep_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("X", dist_picker_ui(ns("X"), NULL, selected = "liste", cont = FALSE, allow_list = TRUE,
                                        list_x = "0, 1, 2", list_p = "0.2, 0.3, 0.5", var = "X")),
      input_section("Y (uafhængig af X)", dist_picker_ui(ns("Y"), NULL, selected = "liste", cont = FALSE, allow_list = TRUE,
                                                         list_x = "0, 1, 2", list_p = "0.4, 0.3, 0.3", var = "Y")),
      input_section("Spørgsmål",
        question_rows_ui(ns, TWOINDEP_QUESTIONS,
          hint = "E[X], Var(X), E[Y], Var(Y) og den simultane tabel gives altid. Tilføj kun det, opgaven spørger om. Skriv i x og y: & er og, | er eller.")),
      input_hint
    ),
    note_ids = c("uafh-sv", "saetning-a2", "betinget", "funktion-sv"), plot = FALSE,
    intro = "Til opgaver, hvor \\(X\\) og \\(Y\\) er uafhængige og har hver sin PMF. Så er \\(P(X = x, Y = y) = P(X = x)P(Y = y)\\). Tilføj spørgsmål om hændelser i \\(x\\) og \\(y\\), betingede sandsynligheder, fordelingen af \\(Z = g(X, Y)\\) eller en kovarians."
  )
}

TWOINDEP_QUESTIONS <- list(
  prob = list(label = "Sandsynlighed P(A)", a = c("A:", "fx x < 2 & y > 1")),
  cond = list(label = "Betinget P(A | B)", a = c("A:", "fx x == 1"), b = c("givet B:", "fx x + y >= 0")),
  dist = list(label = "Fordelingen af Z = g(X, Y)", a = c("Z =", "fx x + y eller y / x")),
  cov  = list(label = "Kovarians Cov(U, V)", a = c("U =", "fx 2*x - 5*y"), b = c("V =", "fx 7*x + 4*y + 1"))
)

mod_twoindep_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X")
    Y <- dist_picker_server("Y")
    qs <- question_rows_server(input, session, TWOINDEP_QUESTIONS)
    res <- reactive(safe_solve(solve_two_indep(X(), Y(), questions = qs()))) |> debounce(400)
    bind_result(output, res)
  })
}

# Simulering ---------------------------------------------------------------------------------
mod_sim_ui <- function(id) {
  ns <- NS(id)
  calc_page(ns,
    tagList(
      input_section("Hvad skal simuleres?",
        radioButtons(ns("mode"), NULL, c("E[g(X)] for en fordeling" = "expect", "I to trin: Y givet X" = "two",
                                         "Et integral ∫ g(x) dx" = "integral")),
        conditionalPanel(sprintf("input['%s'] == 'expect'", ns("mode")),
          dist_picker_ui(ns("X"), "X følger", selected = "exponential"),
          textInput(ns("g"), "g(x)", "sin(x)")),
        conditionalPanel(sprintf("input['%s'] == 'two'", ns("mode")),
          dist_picker_ui(ns("X2"), "X følger", selected = "exponential"),
          selectInput(ns("ydist"), "Givet X = x følger Y", setNames(names(Y_GIVEN_X), vapply(Y_GIVEN_X, `[[`, "", "label")),
                      selected = "normal"),
          uiOutput(ns("yparams")),
          tags$p(class = "input-hint", "Skriv Y's parametre som udtryk i x, fx middelværdi x og varians 1.")),
        conditionalPanel(sprintf("input['%s'] == 'integral'", ns("mode")),
          textInput(ns("gi"), "g(x)", "x*sqrt(x + 2)"),
          layout_columns(col_widths = c(6, 6), num_input(ns("a"), "Fra a", "-2"), num_input(ns("b"), "Til b", "3")))
      ),
      input_section("Simulationen",
        layout_columns(col_widths = c(6, 6),
          num_input(ns("N"), "Antal N", "100000"), num_input(ns("seed"), "Seed", "1")),
        tags$p(class = "input-hint", "Brug det N, opgaven nævner. Samme seed giver samme tal.")
      ),
      input_hint
    ),
    note_ids = c("simulering", "middelvaerdi", "kont-middel"),
    intro = "Til opgaver af typen \"Bestem \\(E[g(X)]\\) ved simulering i R, og angiv R-koden\". Giver R-koden, estimatet med usikkerhed, en sætning om store tals lov og den eksakte værdi til sammenligning."
  )
}

# Startværdier: E[sin X] med X ~ Exponential(2) (18/19) og Y | X ~ N(x, 1) med X ~ Exponential(3) (24/25)
SIM_Y_DEFAULTS <- list(normal = c(mu = "x", sigma2 = "1"), poisson = c(lambda = "x"), exponential = c(lambda = "1/x"),
                       uniform = c(a = "0", b = "x"), binomial = c(n = "10", p = "x"))

mod_sim_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    X <- dist_picker_server("X", defaults = list(lambda = "2"), selected = "exponential")
    X2 <- dist_picker_server("X2", defaults = list(lambda = "3"), selected = "exponential")
    output$yparams <- renderUI({
      req(input$ydist)
      pars <- Y_GIVEN_X[[input$ydist]]$params
      do.call(layout_columns, c(list(col_widths = if (length(pars) == 1) 12 else c(6, 6)),
        lapply(names(pars), function(nm) textInput(session$ns(paste0("y_", nm)), pars[[nm]], SIM_Y_DEFAULTS[[input$ydist]][[nm]]))))
    })
    res <- reactive(safe_solve({
      N <- parse_int(input$N, "N", 10); seed <- parse_int(input$seed, "Seed")
      if (input$mode == "expect") {
        x <- X()
        solve_mc_expect(x$dist, x$P, input$g, N, seed)
      } else if (input$mode == "two") {
        req(input$ydist)
        x <- X2()
        pars <- names(Y_GIVEN_X[[input$ydist]]$params)
        ye <- lapply(setNames(pars, pars), function(nm) input[[paste0("y_", nm)]] %||% SIM_Y_DEFAULTS[[input$ydist]][[nm]])
        solve_mc_two_stage(x$dist, x$P, input$ydist, ye, N, seed)
      } else {
        solve_mc_integral(input$gi, parse_num(input$a, "a"), parse_num(input$b, "b"), N, seed)
      }
    })) |> debounce(600)
    bind_result(output, res)
  })
}

# Startsiden --------------------------------------------------------------------------------
# Opgavetyperne ligger i R/registry.R. Forsiden viser søgning + ét kort pr. kapitel, så den
# ikke vokser i længden, når nye kapitler kommer til. Vejledningen ligger i egne faner.

# Inputregler samlet ét sted, så de ikke skal gentages på hver side
INPUT_RULES <- list(
  c("Brøker og udtryk", "1/3   0.2^2   choose(5,2)/32   exp(-2)   pi/2", "Alle talfelter regner udtrykket ud."),
  c("Decimalkomma", "0,25", "Virker i felter med ét tal. I lister: brug semikolon, fx 0,5; 0,25; 0,25."),
  c("Lister", "1, 2, 3   1:6", "Adskil med komma. 1:6 betyder 1, 2, …, 6."),
  c("Uendelig", "Inf   -Inf", "Fx en tæthed fra 0 til Inf."),
  c("Gange", "2*x   c*x^2", "Skriv altid *. 2x virker ikke."),
  c("Potenser", "0.2^(-2*x)   x^(1/3)   exp(-3*x)", "Sæt parentes om hele eksponenten. 0.2^-2*x betyder (0.2^-2)·x = 25x, ikke 0.2^(−2x). Tilsvarende er x^1/3 = x/3."),
  c("e og exp", "exp(-4*x)   4*exp(-4*x)   exp(1)", "e^(…) skrives exp(…), altså med eksponenten inde i parentesen. exp^(-4*x) og e^(-4*x) virker ikke. Tallet e er exp(1)."),
  c("Funktioner", "sqrt exp log abs sin cos choose factorial", "log er den naturlige logaritme (ln)."),
  c("Betingelser", "x > 1/2   x >= 3 & x <= 5   x == 1 | x == 4   x %% 2 == 0", "& er og, | er eller, == er lig med, %% 2 == 0 er lige tal."),
  c("Parametre", "lambda = 2, alpha = 3", "Under Kontinuert variabel med given PDF og Transformation: parametre som navne med en testværdi."),
  c("Valgfrie felter", "", "Lad feltet stå tomt for at springe det over.")
)

HOWTO <- list(
  c("Svaret", "Hovedsvaret står øverst, stort og dobbeltunderstreget. Eksakte brøker vises før decimaltallet. Andre svar (fx E og Var) står under."),
  c("Mellemregninger", "Ét trin pr. linje: formel, indsatte tal, resultat. Skrevet så de kan skrives af i hånden."),
  c("Plot", "Tryk \"Tegn plot\" for PMF/PDF og CDF med en forklaring under. Plottet regnes kun, når det vises."),
  c("Tabel og R-kode", "Under plottet: en tabel og R-kode, der giver samme resultat. \"Kopiér\" kopierer koden, fx til statistiklaboratoriet."),
  c("Formler", "Nederst på hver side: de relevante definitioner fra noterne. Alle noter kan søges under Noter."),
  c("Øvetilstand", "Slå til øverst til højre. Så vises ét trin ad gangen, og svaret skjules, til alle trin er vist."),
  c("Fejl", "Står der \"Tjek input:\", forklarer teksten, hvad der er galt, og hvordan det rettes.")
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
      where <- paste0(sprintf("Kap. %s · %s", ch$nr, p$title), if (!is.null(t$hint)) paste(" →", t$hint) else "")
      items <- c(items, list(result_item(t$q, where, p$id, t$tab, extra = ch$title)))
    }
    for (pl in ch$planned) {
      items <- c(items, list(result_item(pl, sprintf("Kap. %s · %s · kommer", ch$nr, ch$title), planned = TRUE)))
    }
  }
  for (p in TOOLS) for (t in p$types) {
    where <- paste0(p$title, if (!is.null(t$hint)) paste(" →", t$hint) else "")
    items <- c(items, list(result_item(t$q, where, p$id, t$tab)))
  }
  tags$ul(class = "start-results", items)
}

chapter_card <- function(ch) {
  ready <- length(ch$pages) > 0
  # Ét kapitel med kun én side: titlen er selv linket, så siden ikke står to gange
  single <- length(ch$pages) == 1
  tags$section(class = paste("chap-card", if (!ready) "planned"),
    tags$div(class = "chap-head",
      icon_for(ch$nr),
      tags$div(class = "chap-head-text",
        tags$span(class = "chap-nr", paste("Kap.", ch$nr)),
        tags$h3(class = "chap-title",
                if (single) goto_link(ch$pages[[1]]$id, ch$title, class = "chap-title-link") else ch$title)),
      if (!ready) tags$span(class = "chap-status", "kommer")),
    tags$p(class = "chap-about", ch$about),
    if (single) NULL else if (ready) {
      tags$ul(class = "chap-pages", lapply(ch$pages, function(p) tags$li(goto_link(p$id, p$title, class = "chap-link"))))
    } else {
      n <- length(ch$planned)
      tags$ul(class = "chap-planned",
        lapply(ch$planned[seq_len(min(3, n))], tags$li),
        if (n > 3) tags$li(class = "chap-more", sprintf("og %d mere", n - 3)))
    }
  )
}

mod_guide_ui <- function(id) {
  ns <- NS(id)
  find <- tags$div(class = "start-find",
    tags$div(class = "start-hero",
      tags$h1("Hvad spørger opgaven om?"),
      tags$label(class = "start-search", `for` = ns("q"),
        tags$span(class = "start-search-icon", svg_icon(ICONS$quick, 22)),
        tags$input(id = ns("q"), type = "search", class = "start-search-input", autocomplete = "off",
                   placeholder = "Skriv fx betinget, median, terning, transformation eller simuler",
                   `aria-label` = "Søg efter opgavetype")),
      tags$p(class = "input-hint", "Enter åbner det første træf. Eller vælg et kapitel nedenfor.")),
    start_results(),
    tags$p(class = "start-empty", hidden = NA, "Ingen opgavetyper matcher. Prøv et kortere ord, eller ryd feltet for at se kapitlerne."),
    tags$div(class = "chapter-area",
      lapply(PARTS, function(pt) tags$div(class = "part",
        tags$h2(class = "part-title", pt$title),
        tags$div(class = "chap-grid", lapply(pt$chapters, chapter_card)))),
      tags$div(class = "part",
        tags$h2(class = "part-title", "Værktøjer og noter"),
        tags$div(class = "chap-grid",
          lapply(TOOLS, function(p) tags$section(class = "chap-card",
            tags$div(class = "chap-head", icon_for(p$id),
              tags$div(class = "chap-head-text", tags$h3(class = "chap-title", goto_link(p$id, p$title, class = "chap-title-link")))),
            tags$p(class = "chap-about", p$types[[1]]$q))),
          tags$section(class = "chap-card",
            tags$div(class = "chap-head", icon_for("notes"),
              tags$div(class = "chap-head-text", tags$h3(class = "chap-title", goto_link("notes", "Noter", class = "chap-title-link")))),
            tags$p(class = "chap-about", "Definitioner, formler og R-oversigter fra alle kapitler, med søgning.")))))
  )
  tags$div(class = "start-page",
    navset_underline(id = ns("tab"),
      nav_panel("Find beregner", find, value = "find"),
      nav_panel("Sådan skriver du input", tags$div(class = "start-help", howto_input()), value = "input"),
      nav_panel("Sådan læser du resultatet", tags$div(class = "start-help", howto_read()), value = "read")
    )
  )
}

howto_input <- function() {
  tagList(
    tags$p(class = "page-intro", "Alle talfelter er tekstfelter, så du kan skrive brøker og udtryk. Reglerne her gælder på alle sider."),
    tags$table(class = "rules",
      tags$thead(tags$tr(tags$th("Hvad"), tags$th("Eksempel"), tags$th("Bemærk"))),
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
    tags$p(class = "page-intro", "Alle sider er bygget ens: input til venstre, resultatet på papiret til højre, i den rækkefølge du skal bruge det."),
    tags$div(class = "howto", lapply(HOWTO, function(h) tags$div(tags$h3(h[1]), tags$p(h[2]))))
  )
}

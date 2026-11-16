# Startsiden ---------------------------------------------------------------------------------
#
# Opgavetyperne ligger i R/registry.R. Forsiden viser søgning + ét kort pr. kapitel, så den
# ikke vokser i længden, når nye kapitler kommer til. Vejledningen ligger i egne faner.

# Inputregler samlet ét sted, så de ikke skal gentages på hver side
INPUT_RULES <- list(
  c("Brøker og udtryk", "1/3   0.2^2   choose(5,2)/32   exp(-2)   pi/2", "Alle talfelter regner udtrykket ud."),
  c("Decimalkomma", "0,25", "Virker i felter med ét tal. I lister: brug semikolon, fx 0,5; 0,25; 0,25."),
  c("Lister", "1, 2, 3   1:6", "Adskil med komma. 1:6 betyder 1, 2, …, 6."),
  c("Uendelig", "Inf   -Inf", "Fx en tæthed fra 0 til Inf."),
  c("Gange", "2*x   c*x^2", "Skriv altid *. 2x virker ikke."),
  c("Potenser", "0.2^(-2*x)   x^(1/3)   exp(-3*x)",
    "Sæt parentes om hele eksponenten. 0.2^-2*x betyder (0.2^-2)·x = 25x, ikke 0.2^(−2x). Tilsvarende er x^1/3 = x/3."),
  c("e og exp", "exp(-4*x)   4*exp(-4*x)   exp(1)",
    "e^(…) skrives exp(…), altså med eksponenten inde i parentesen. exp^(-4*x) og e^(-4*x) virker ikke. Tallet e er exp(1)."),
  c("Funktioner", "sqrt exp log abs sin cos choose factorial", "log er den naturlige logaritme (ln)."),
  c("Betingelser", "x > 1/2   x >= 3 & x <= 5   x == 1 | x == 4   x %% 2 == 0",
    "& er og, | er eller, == er lig med, %% 2 == 0 er lige tal."),
  c("Parametre", "lambda = 2, alpha = 3",
    "Under Kontinuert variabel med given PDF og Transformation: parametre som navne med en testværdi."),
  c("Valgfrie felter", "", "Lad feltet stå tomt for at springe det over.")
)

HOWTO <- list(
  c("Svaret",
    "Hovedsvaret står øverst, stort og dobbeltunderstreget. Eksakte brøker vises før decimaltallet. Andre svar (fx E og Var) står under."),
  c("Mellemregninger", "Ét trin pr. linje: formel, indsatte tal, resultat. Skrevet så de kan skrives af i hånden."),
  c("Plot", "Tryk \"Tegn plot\" for PMF/PDF og CDF med en forklaring under. Plottet regnes kun, når det vises."),
  c("Tabel og R-kode",
    "Under plottet: en tabel og R-kode, der giver samme resultat. \"Kopiér\" kopierer koden, fx til statistiklaboratoriet."),
  c("Formler", "Nederst på hver side: de relevante definitioner fra noterne. Alle noter kan søges under Noter."),
  c("Øvetilstand", "Slå til øverst til højre i resultatet. Så vises ét trin ad gangen, og svaret skjules, til alle trin er vist. Den gælder for alle sider."),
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
  items <- c(items, list(
    result_item("Gamle eksamenssæt: se opgaven, og hvordan den løses med værktøjet", "Pensum opgaver · Eksamenssæt",
                "eksamen", extra = "eksamen eksamensopgave opgaver øv"),
    result_item("Opgaverne fra ugesedlerne 1–10, og hvordan de løses med værktøjet", "Pensum opgaver · Ugesedler",
                "ugesedler", extra = "ugeseddel uge opgaver øvelse aflevering afleveringsopgave øv")))
  tags$ul(class = "start-results", items)
}

# Informationsboksen om Pensum opgaver (Kenan, 16.11.2026). Antallet af sæt og opgaver tælles fra vejledningerne
practice_info_box <- function() {
  n_saet <- length(EKSAMEN_VEJLEDNING)
  n_eks <- sum(lengths(EKSAMEN_VEJLEDNING))
  n_uge <- sum(vapply(UGESEDDEL_VEJLEDNING, function(u) length(u$opgaver), 1L))
  kol <- function(ikon, side, titel, tekst, link) {
    tags$div(class = "pi-col",
      tags$div(class = "chap-head", icon_for(ikon),
        tags$div(class = "chap-head-text",
          tags$h3(class = "chap-title", goto_link(side, titel, class = "chap-title-link")))),
      tags$p(class = "chap-about", tekst),
      goto_link(side, link, class = "chap-link"))
  }
  tags$section(class = "pi-box",
    tags$h2(class = "pi-title", "Øv dig på rigtige opgaver under Pensum opgaver"),
    tags$p(class = "pi-lead",
           "I menuen Pensum opgaver ligger de gamle eksamenssæt og opgaverne fra ugesedlerne. Til hver opgave står der, hvilken side i værktøjet der løser den, og præcis hvad du skal skrive i felterne."),
    tags$div(class = "pi-cols",
      kol("eksamen", "eksamen", "Eksamenssæt",
          sprintf("%d sæt fra vinter 2017/18 til sommer 2026, i alt %d opgaver. Opgaven vises, som den står i sættet.",
                  n_saet, n_eks),
          "Åbn Eksamenssæt"),
      kol("ugesedler", "ugesedler", "Ugesedler",
          sprintf("%d opgaver fra ugesedlerne 1–10, skrevet pænt med formler. Ugens udfordring er ikke med.", n_uge),
          "Åbn Ugesedler")),
    tags$h3(class = "pi-sub", "Sådan bruger du vejledningen"),
    tags$ol(class = "pi-steps",
      tags$li("Vælg sæt eller uge og en opgave i venstre side. Forrige og Næste bladrer."),
      tags$li("Prøv selv først. Under opgaven står \"Sådan løser du den med værktøjet\": hvilken side du skal bruge."),
      tags$li("Tabellen Felt → Skriv eller vælg viser, hvad der skal stå i hvert felt. \"Udfyld siden for mig\" åbner siden og skriver det hele ind. \"Gå til siden\" åbner den, så du selv kan taste."),
      tags$li("Facit står nederst. \"I hånden\" i opgavelisten betyder, at opgaven eller en del af den skal regnes i hånden; en boks forklarer hvorfor. \"Værktøjet indsætter en værdi\" betyder, at et bogstav fra opgaven (fx θ) er erstattet af et tal.")))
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
      tags$ul(class = "chap-pages",
              lapply(ch$pages, function(p) tags$li(goto_link(p$id, p$title, class = "chap-link"))))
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
    tags$p(class = "start-empty", hidden = NA,
           "Ingen opgavetyper matcher. Prøv et kortere ord, eller ryd feltet for at se kapitlerne."),
    tags$div(class = "chapter-area",
      practice_info_box(),
      lapply(PARTS, function(pt) tags$div(class = "part",
        tags$h2(class = "part-title", pt$title),
        tags$div(class = "chap-grid", lapply(pt$chapters, chapter_card)))),
      tags$div(class = "part",
        tags$h2(class = "part-title", "Værktøjer og noter"),
        tags$div(class = "chap-grid",
          lapply(TOOLS, function(p) tags$section(class = "chap-card",
            tags$div(class = "chap-head", icon_for(p$id),
              tags$div(class = "chap-head-text",
                       tags$h3(class = "chap-title", goto_link(p$id, p$title, class = "chap-title-link")))),
            tags$p(class = "chap-about", p$types[[1]]$q))),
          tags$section(class = "chap-card",
            tags$div(class = "chap-head", icon_for("notes"),
              tags$div(class = "chap-head-text",
                       tags$h3(class = "chap-title", goto_link("notes", "Noter", class = "chap-title-link")))),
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
    tags$p(class = "page-intro",
           "Alle talfelter er tekstfelter, så du kan skrive brøker og udtryk. Reglerne her gælder på alle sider."),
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
    tags$p(class = "page-intro",
           "Alle sider er bygget ens: input til venstre, resultatet på papiret til højre, i den rækkefølge du skal bruge det."),
    tags$div(class = "howto", lapply(HOWTO, function(h) tags$div(tags$h3(h[1]), tags$p(h[2]))))
  )
}

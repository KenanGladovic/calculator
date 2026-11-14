# Register over hele pensum ---------------------------------------------------------------
#
# Én kilde til menuen, modul-serverne og forsiden. Et nyt kapitel eller en ny side
# tilføjes KUN her (plus selve modulet i R/mod_*.R):
#
#   reg_page(id, titel, ui-funktion, server-funktion, types = list(qt("opgaveformulering"), ...))
#
# id bruges både som modul-id og som nav-value, så den skal være unik.
# Et kapitel uden sider vises på forsiden som "kommer" med de planlagte opgavetyper,
# men ikke i menuen, så der aldrig er døde links.
#
# Menuen har ét punkt pr. kapitel (bogens mentale model). Delene (title) bruges kun
# til at gruppere kapitelkortene på forsiden.

# Én opgavetype, som den formuleres i eksamensopgaverne. tab = underfane på siden
qt <- function(q, hint = NULL, tab = NULL) list(q = q, hint = hint, tab = tab)

reg_page <- function(id, title, ui, server, types = list()) {
  list(id = id, title = title, ui = ui, server = server, types = types)
}

reg_chapter <- function(nr, title, about, pages = list(), planned = character(), menu = NULL) {
  list(nr = nr, title = title, about = about, pages = pages, planned = planned,
       menu = if (is.null(menu)) paste(nr, title) else menu)
}

PARTS <- list(
  list(title = "Sandsynlighed", chapters = list(
    reg_chapter("1", "Grundlæggende sandsynlighed", "Hændelser, betinget sandsynlighed, uafhængighed og Bayes.",
                menu = "1 Sandsynlighed", list(
      reg_page("two", "To hændelser", mod_two_events_ui, mod_two_events_server, list(
        qt("P(A), P(B) og én oplysning mere: snit, forening, betinget, uafhængig"))),
      reg_page("three", "Tre hændelser", mod_three_events_ui, mod_three_events_server, list(
        qt("Inklusion–eksklusion for tre hændelser, P(ingen), P(præcis én)"))),
      reg_page("space", "Endeligt udfaldsrum", mod_space_ui, mod_space_server, list(
        qt("Terninger og mønter: A = lige første kast, B = sum ≥ 10"),
        qt("Er A og B betinget uafhængige givet C?"))),
      reg_page("bayes", "Total sandsynlighed og Bayes", mod_bayes_ui, mod_bayes_server, list(
        qt("Test og sygdom: P(syg | positiv test)"),
        qt("Loven om total sandsynlighed med en klassedeling"))),
      reg_page("mix", "Total sandsynlighed og Bayes med fordelinger", mod_mix_ui, mod_mix_server, list(
        qt("Mønt vælger fordeling: P(krone | 4 ≤ X ≤ 7)")))
    )),
    reg_chapter("2", "Kombinatorik", "Tælleregler og sandsynlighed ved optælling.", list(
      reg_page("komb", "Kombinatorik", mod_komb_ui, mod_komb_server, list(
        qt("Antal måder: ordnet eller uordnet, med eller uden tilbagelægning"),
        qt("Ordninger af bogstaver med gentagelser (multinomial)"))))
    )
  )),
  list(title = "Stokastiske variable", chapters = list(
    reg_chapter("3", "Diskrete stokastiske variable", "PMF, CDF, middelværdi, varians og standardfordelinger.",
                menu = "3 Diskrete", list(
      reg_page("disc", "Standardfordelinger", mod_disc_ui, mod_disc_server, list(
        qt("Binomial, Poisson, Geometric …: P(X ≤ x), E[X], Var(X)"),
        qt("Argumentér for, hvilken fordeling du vil vælge til at beskrive antallet", "begrundelsen i første trin"),
        qt("Mindste antal forsøg, så P(…) ≥ q", "Fraktil"))),
      reg_page("cdisc", "Diskret variabel med given PMF", mod_custom_disc_ui, mod_custom_disc_server, list(
        qt("P(X = x) = c·x: find c, E[g(X)] og fordelingen af g(X)"),
        qt("Fordeling givet som trappe-CDF", "Trappe-CDF"),
        qt("Betinget sandsynlighed for en variabel med given PMF: P(X = x | X > 0), P(X ≤ 1 | X ≥ 1)",
           "Betinget af B"))),
      reg_page("twoindep", "To uafhængige variable", mod_twoindep_ui, mod_twoindep_server, list(
        qt("X og Y uafhængige med givne marginaler: P(X < 2, Y > 1)"),
        qt("Betinget: P(Y = 2 | X + Y = 2), og fordelingen af Z = g(X, Y)")))
    )),
    reg_chapter("4", "Kontinuerte stokastiske variable", "Tætheder, standardfordelinger og transformationer.",
                menu = "4 Kontinuerte", list(
      reg_page("cont", "Standardfordelinger", mod_cont_ui, mod_cont_server, list(
        qt("Normal, eksponential, gamma: P(X ≤ x), fraktil, f(x)"),
        qt("Argumentér for, hvilken fordeling du vil vælge (kontinuert)", "begrundelsen i første trin"),
        qt("Hukommelsesløshed: P(X > s + t | X > s)"))),
      reg_page("ccont", "Kontinuert variabel med given PDF", mod_custom_cont_ui, mod_custom_cont_server, list(
        qt("f(x) = c·…: find c, F(x), P(a < X < b), E[X], median"),
        qt("Fordeling givet som F(x) = x³", "Fordelingsfunktion"),
        qt("Betinget sandsynlighed for en variabel med given PDF: P(X > 3/4 | X > 1/2)", "Hændelser og betingelser"),
        qt("Svar med parametre λ, α, θ: tjek dit udtryk", "Symbolske parametre"))),
      reg_page("trans", "Transformation Y = g(X)", mod_transform_ui, mod_transform_server, list(
        qt("Vis at K = ⌈X⌉ har en geometrisk fordeling, når X ~ Exponential(λ), og find dens parameter", "ceiling(x)"),
        qt("Find sandsynligheden for K > 7 givet X > 6", "Sandsynlighed P(A | B)"),
        qt("Y = g(X): find f_Y(y), og har Y en kendt standardfordeling?"),
        qt("Y = X² eller |X| (ikke-monoton g)")))
    )),
    reg_chapter("5", "To stokastiske variable", "Simultane fordelinger, kovarians og betingning.",
                menu = "5 To variable", list(
      reg_page("jpmf", "Simultan PMF (tabel)", mod_jpmf_ui, mod_jpmf_server, list(
        qt("Simultan PMF givet i en tabel: marginale PMF'er, E[X], Cov(X, Y), er X og Y uafhængige?"),
        qt("P(X = 1 eller Y = 2), P(X + Y = 2 | Y = 1)", "Spørgsmål"),
        qt("Betinget PMF P_{X|Y}(x | y) og E[X | Y = y]", "Betinget PMF"),
        qt("Lad Z = |X|. Angiv den simultane PMF for (Z, Y) ved hjælp af en tabel", "Simultan PMF for (Z, W)"),
        qt("Udfyld de manglende sandsynligheder i tabellen ud fra marginalerne", "? i tabellen"),
        qt("Simultan PMF givet ved en formel, fx (2x² + y² + 1)/21", "Formel i x og y"),
        qt("Vælg et punkt helt tilfældigt fra mængden C = {(x, y) heltal : x² + |y| ≤ 2}",
           "Punkt valgt tilfældigt fra en mængde C"),
        qt("Er hændelserne {X = 1} og {Y = 2} uafhængige?", "Spørgsmål"))),
      reg_page("jpdf", "Simultan tæthed", mod_jpdf_ui, mod_jpdf_server, list(
        qt("Simultan tæthed på et område, fx 0 < y < x < 1: marginal tæthed f_X, er X og Y uafhængige?"),
        qt("Beregn P(Y ≤ 2X²). Lav en skitse, der viser integrationsområdet", "Sandsynlighed P(A)"),
        qt("Beregn E[XY] eller E[X/Y] for en simultan tæthed", "Middelværdi"),
        qt("Find konstanten c i f(x, y) = c·xy²", "skriv c i f"),
        qt("Find marginalen f_Y(y) og den betingede tæthed f_{X|Y}(x | 1)", "Betinget tæthed"),
        qt("Uniformt fordelt på enhedscirklen eller kvadratet", "f = 1/π eller 1"))),
      reg_page("cov", "Kovarians og varians af summer", mod_cov_ui, mod_cov_server, list(
        qt("Beregn Cov(2X − 5Y, 7X + 4Y + 1) og Var(2X − Y)"),
        qt("Cov(X + Y, X − Y) med X ~ Exponential(1) og Y ~ Exponential(2) uafhængige"),
        qt("Cov(X − Y², X + Y²) for uafhængige N(0, 1)", "momenter"),
        qt("Er U og V positivt eller negativt korrelerede? ρ(U, V)", "Korrelation"))),
      reg_page("totvar", "Betinget forventning og total varians", mod_totvar_ui, mod_totvar_server, list(
        qt("Givet X = x er Y ~ N(x, 1): find E[Y] og Var(Y)"),
        qt("Loven om total forventning og total varians, E[Y | X] og Var(Y | X)")))
    )),
    reg_chapter("6", "Flere variable og grænser", "Min og maks, summer af uafhængige variable og MGF (delvist pensum).",
                menu = "6 Flere variable", list(
      reg_page("minmax", "Min, maks og summer", mod_minmax_ui, mod_minmax_server, list(
        qt("Find fordelingen for Y = min{X₁, X₂} med X₁ ~ Exponential(λ₁) og X₂ ~ Exponential(λ₂)"),
        qt("Beregn middelværdien af Y = min{X₁, …, Xₙ} for n uafhængige Exponential(λ)", "n ens variable"),
        qt("Vis at Z = min{X, Y} er geometrisk fordelt og find parameteren", "Geometric"),
        qt("Maksimum af uafhængige variable: F_max(y) = F₁(y)F₂(y)", "max"),
        qt("Summen af uafhængige Gamma, Exponential, Poisson eller Binomial (Sætning B)", "Sum af uafhængige variable"),
        qt("Tilfældig sum V = Σ Yᵢ fra i = 0 til X: udregn E[V]", "Tilfældig sum")))),
      planned = c(
      "Momentgenererende funktion M_X(r), M′(0) = E[X] (6.1.3)",
      "Markov- og Chebyshev-ulighed (6.2.2, muligvis)"))
  )),
  list(title = "Statistik", chapters = list(
    reg_chapter("7", "Grænsesætninger",
                "Store tals lov, den centrale grænseværdisætning og konvergens (delvist pensum).",
                menu = "7 Grænser", list(
      reg_page("clt", "Normalapproksimation (CLT)", mod_clt_ui, mod_clt_server, list(
        qt("Sandsynligheden for mellem 490 og 510 dødsulykker med Poisson(500): eksakt og med normalapproksimation"),
        qt("Mindst 3050 færdselsuheld med Poisson(3000), 180 eller færre med Poisson(200)"),
        qt("Normalapproksimation med kontinuitetskorrektion", "korr."),
        qt("Hvor stor skal n vælges for at X̄ er højest 0.4 fra μ med 95 % sikkerhed?", "Mindste n"))))),
    reg_chapter("8", "Statistisk inferens", "Estimation, konfidensintervaller, test og regression.",
                menu = "8 Inferens", list(
      reg_page("ttest", "Konfidensinterval og test", mod_ttest_ui, mod_ttest_server, list(
        qt("Opstil en statistisk model og test H₀: μ = μ₀ på signifikansniveau α (t-test)"),
        qt("Lav et 95 % konfidensinterval for μ, og forklar hvad det beskriver"),
        qt("Find p-værdien og forklar hvad p-værdien betyder", "p-værdi"),
        qt("Ensidet test: H₁: μ > μ₀ eller μ < μ₀ med x̄, s² og n givet", "x̄, s² og n er givet"),
        qt("Test om en andel p er 1/2 (z-test), konfidensinterval for p", "Andel p"),
        qt("Konfidensinterval for variansen σ² (χ²-fordelingen)", "Varians σ²"))),
      reg_page("pivot", "Pivot og konfidensinterval for θ", mod_pivot_ui, mod_pivot_server, list(
        qt("Find fordelingen af Q og forklar hvorfor Q er en pivot"),
        qt("Vis at [3/(12 + z₀.₀₂₅) X̄, 3/(12 − z₀.₀₂₅) X̄] er et 95 % konfidensinterval for θ, Xᵢ ~ N(4θ, θ²)"),
        qt("Beregn konfidensintervallet med data og test H₀: θ = θ₀ med intervallet"),
        qt("Konfidensinterval for θ, når Xᵢ ~ Exponential(θ): θ(X₁ + … + Xₙ) ~ Gamma(n, 1)", "Exponential"))),
      reg_page("estim", "Estimatorer og MLE", mod_estim_ui, mod_estim_server, list(
        qt("Bestem bias og mean squared error (MSE) for estimatoren"),
        qt("Xᵢ har PDF 2θ⁻²x for 0 < x < θ: udregn E[X₁] og Var(X₁), og afgør om estimatoren er unbiased", "Egen tæthed"),
        qt("Afgør hvilket af de to estimater der er bedst", "Estimator 2"),
        qt("Bestem maksimum likelihood-estimatet (MLE) for θ", "Maksimum likelihood"),
        qt("Udregn MLE for μ og σ² i en normalfordeling. Er de unbiased?", "Normal"),
        qt("Xᵢ har PMF θ/4 for x = 1, θ/2 for x = 2 …: find MLE ud fra de observerede værdier", "PMF givet som tabel"),
        qt("Bestem den værdi af parameteren p, hvor X₁ har middelværdi 0", "PMF givet som tabel"),
        qt("Find loglikelihood-funktionen for et generelt n, og beregn MLE", "Egen tæthed"))),
      reg_page("regr", "Simpel lineær regression", mod_regr_ui, mod_regr_server, list(
        qt("Find maksimum likelihood-estimaterne β̂₀ og β̂₁ for afskæringen og hældningen"),
        qt("Bestem den estimerede regressionslinje ŷ for en x-værdi på x = 2", "Forudsigelse"),
        qt("Opstil en passende model for data, og find et estimat for y ved en given x", "Forudsigelse"),
        qt("Angiv et estimat for hældningen β₁, og angiv bias og MSE for estimatet", "Bias og MSE"),
        qt("Er β̂₁ unbiased? Find MSE(β̂₁)", "Bias og MSE"),
        qt("Beregn og fortolk coefficient of determination r²", "Coefficient of determination"),
        qt("Fittede værdier og residualer", "residualer"))),
      reg_page("crit", "Test med kritisk værdi og styrke", mod_crit_ui, mod_crit_server, list(
        qt("Accepter H₀, hvis X ≤ c: bestem c, så testet har signifikansniveau α = 0.05"),
        qt("Vis at c = 0.4247 giver et test med signifikansniveau α = 0.05", "c er givet"),
        qt("Kan du acceptere H₀, hvis du har observeret værdien 2.3?", "Observeret værdi"),
        qt("Udregn styrken for testet (sandsynligheden for type II-fejl β)", "Parameter under H₁"),
        qt("Test baseret på kun én observation X, der er χ²-fordelt eller eksponentialfordelt", "Fordeling"),
        qt("Én observation med tæthed 2x under H₀ og 3x² under H₁", "Egen tæthed")))),
      planned = c(
      "χ², t og F: fraktiler og halesandsynligheder"))
  )),
  list(title = "Markovkæder", chapters = list(
    reg_chapter("11.2", "Markovkæder", "Overgangsmatricer, klassifikation og langtidsopførsel.",
                menu = "11 Markov", list(
      reg_page("markov", "Markovkæder", mod_markov_ui, mod_markov_server, list(
        qt("Bestem P(X₂ = 3 | X₀ = 1) for en Markovkæde med overgangsmatrix P", "Sandsynlighed"),
        qt("Bestem P(X₁ = 4, X₂ = 4 | X₀ = 3): sandsynligheden for en bestemt vej", "Sandsynlighed"),
        qt("Find fordelingen af X₂, når X₀ har en given startfordeling", "Fordelingen af Xₙ"),
        qt("Bestem E[X₁] eller E[X₂ | X₀ = 1]", "Middelværdi"),
        qt("Bestem P(X₀ = 1 | X₂ = 2) (Bayes baglæns i tid)", "Fordelingen af X₀ givet"),
        qt("Angiv klasserne, og afgør om de er rekurrente eller transiente", "gives altid"),
        qt("Er kæden irreducibel og aperiodisk? Bestem perioden", "gives altid"),
        qt("Bestem den stationære fordeling. Er den entydig?", "gives altid"),
        qt("Har kæden en grænsefordeling? Bestem lim P(Xₙ = j)", "gives altid"),
        qt("Middelventetid tilbage til en tilstand (mean return time), 1/πⱼ", "Middelventetid tilbage"),
        qt("Forventet antal skridt fra tilstand 3 til tilstand 2 (mean hitting time)", "Middelventetid fra i til j"),
        qt("Sandsynligheden for at blive absorberet i tilstand 1", "absorption"),
        qt("Forventet tid til absorption", "Forventet tid til absorption"),
        qt("Overgangsmatricen for Yₙ = X₂ₙ", "Kæden Yₙ"),
        qt("Overgangsdiagram: skriv pilene, og få matricen og diagrammet", "pile")))))
  ))
)

# Værktøjer på tværs af kapitlerne
TOOLS <- list(
  reg_page("sim", "Simulering", mod_sim_ui, mod_sim_server, list(
    qt("Bestem E[g(X)] ved simulering i R, og angiv R-koden", "E[g(X)]"),
    qt("Bestem EY og Var(Y) ved simulering af N udfald af Y = g(X)", "E[g(X)]"),
    qt("Givet X = x er Y normalfordelt med middelværdi x: simuler Y", "I to trin"),
    qt("Beregn integralet ved hjælp af Monte Carlo simulation i R", "Integral"),
    qt("Hvad siger de store tals lov, og hvordan bruges den her?", "sætningen under mellemregningerne"))),
  reg_page("cas", "Lommeregner", mod_cas_ui, mod_cas_server, list(
    qt("Forenkl et udtryk, fx exp(2 log x) · x³ eller (x²)³/x", "Forenkl"),
    qt("Gang en parentes ud, fx (x + 1)²", "Gang ud"),
    qt("Differentiér en funktion, fx x²e⁻ˣ, også flere gange", "Differentiér"),
    qt("Løs en ligning, fx e^{2x} − 1 = 3 eller x² = 4", "Løs ligning"),
    qt("Beregn en sum, fx Σ 1/2ᵏ eller summen af en PMF", "Sum Σ"),
    qt("Grænseværdi, fx (1 + 1/n)ⁿ for n → ∞ eller sin(x)/x for x → 0", "Grænseværdi"),
    qt("Regn et tal ud eksakt, fx 1/3 + 1/6 eller choose(52, 5)", "Beregn værdi"))),
  reg_page("integ", "Integraler", mod_integ_ui, mod_integ_server, list(
    qt("Beregn et dobbeltintegral over et område D, fx 0 < y < x < 1", "Dobbelt"),
    qt("Rumfang under grafen af f(x, y): ∬ f(x, y) dy dx", "Dobbelt"),
    qt("Areal under grafen: ∫ f(x) dx fra a til b, med plot", "Enkelt"),
    qt("Stamfunktion ∫ g(x) dx, og tjek af et eksakt integral, fx ∫ x sin x dx", "Enkelt, uden grænser"),
    qt("Byt integrationsrækkefølgen (Fubini): dy dx eller dx dy", "Rækkefølge"))),
  reg_page("draw", "Tegn mængde", mod_draw_ui, mod_draw_server, list(
    qt("Lav en skitse, der viser integrationsområdet"),
    qt("Tegn mængden {(x, y) : 0 ≤ y ≤ x ≤ 1} eller enhedscirklen x² + y² ≤ 1"),
    qt("Hvor skærer grænserne hinanden? Hjørnerne af området", "hjørnerne"),
    qt("Areal af et område (til uniform fordeling: tæthed = 1/areal)", "Areal"))),
  reg_page("mc", "Multiple choice-tjek", mod_mc_ui, mod_mc_server, list(
    qt("List uden argumenter alle korrekte udsagn blandt de 10 nedenstående"),
    qt("Multiple choice: tjek hvert udsagn som sikkert sand, sikkert falsk eller i tvivl"),
    qt("Udsagn om fordelinger: X - Y ~ N(2, 8), X² ~ χ²(1), Y - X ~ Poisson(1)", "fordeling"),
    qt("Udsagn om E, Var, Cov og korrelation for uafhængige variable", "sammenligning"),
    qt("Udsagn med en parameter: for alle s > 0, når n er meget stor", "parameter"))),
  reg_page("quick", "Hurtige opslag", mod_quick_ui, mod_quick_server, list(
    qt("Φ(x), Φ⁻¹(p) og binomialkoefficient"),
    qt("Mindste n, så 1 − (5/6)ⁿ ≥ 1/2", "Mindste n", tab = "minn"),
    qt("R-funktioner for fordelingerne: pnorm, dbinom, qgeom, rexp …", "Fordelinger i R", tab = "rfun")))
)

# Alle færdige sider (til serverne og søgningen)
all_pages <- function() {
  pgs <- list()
  for (pt in PARTS) for (ch in pt$chapters) for (p in ch$pages) pgs[[p$id]] <- c(p, list(chapter = ch$nr, chapter_title = ch$title))
  for (p in TOOLS) pgs[[p$id]] <- c(p, list(chapter = NULL, chapter_title = "Værktøjer"))
  pgs
}

# Menuen: ét punkt pr. kapitel, med bogens nummer ("3 Diskrete"), så menuen følger bogen.
# Et kapitel med én side er et direkte link; med flere sider en dropdown med kapitlets
# fulde titel som overskrift. Kapitler uden færdige sider udelades (ingen døde links).
registry_nav <- function() {
  menus <- list()
  for (pt in PARTS) for (ch in pt$chapters) {
    if (!length(ch$pages)) next
    if (length(ch$pages) == 1) {
      p <- ch$pages[[1]]
      menus <- c(menus, list(nav_panel(ch$menu, p$ui(p$id), value = p$id)))
      next
    }
    items <- c(list(nav_item(tags$h6(class = "dropdown-header", sprintf("Kap. %s · %s", ch$nr, ch$title)))),
               lapply(ch$pages, function(p) nav_panel(p$title, p$ui(p$id), value = p$id)))
    menus <- c(menus, list(do.call(nav_menu, c(list(ch$menu), items))))
  }
  tools <- lapply(TOOLS, function(p) nav_panel(p$title, p$ui(p$id), value = p$id))
  c(menus, list(do.call(nav_menu, c(list("Værktøjer"), tools))))
}

registry_servers <- function() {
  for (p in all_pages()) p$server(p$id)
}

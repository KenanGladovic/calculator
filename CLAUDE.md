# Eksamensberegner – projektoversigt

## Hvad er værktøjet?

En lokal R Shiny-app til kurset **Introduktion til sandsynlighedsteori og statistik** (Aarhus Universitet, efterår 2026, Markus Kiderlen). Lærebog: Pishro-Nik, *Introduction to Probability, Statistics and Random Processes*.

Den bruges som **lommeregner og opslagsværk til eksamen**, og til at øve undervejs i kurset. Til hver opgavetype giver den:

- svaret, som eksakt brøk når det er muligt, og dobbeltunderstreget
- mellemregningerne i rækkefølge (formel → indsatte tal → resultat), skrevet så de kan skrives af i hånden
- R-kode, der giver samme resultat (bruges også til statistiklaboratoriet)
- de relevante formler og definitioner fra noterne
- en øvetilstand, der viser ét trin ad gangen og skjuler svaret til sidst

## Eksamensregler, som styrer designet

- 4 timers skriftlig eksamen på papir. Besvarelsen afleveres håndskrevet.
- Egen computer må bruges som lommeregner. Noter og e-bøger på computeren er tilladt.
- **Intet internet.** Alt skal virke offline: ingen CDN'er, ingen web-fonte, ingen netværkskald.
- **Ingen generativ AI.** Appen skal være ren, deterministisk R. Der må aldrig komme API-kald til sprogmodeller i den.
- Computeren skal køre på batteri, så der bruges ingen tunge animationer.

## Kursets pensum (fra kursusbeskrivelsen)

Stokastiske variable, uafhængighed, fordelinger, middelværdi, varians, kovarians, transformerede variable, standardfordelinger (normal, eksponential, Poisson, binomial), estimation, hypotesetest, konfidensintervaller, simpel regression, Markovkæder og R. Den præcise liste over kapitler og afsnit kommer senere.

## Kør og test

```r
# fra projektmappen
shiny::runApp(launch.browser = TRUE)
testthat::test_dir("tests/testthat")
```

- Brug **ikke** `source("app.R")`. Shiny indlæser kun `R/`-mappen automatisk ved `runApp()`.
- På Windows: `start_windows.bat` finder selv Rscript under `C:\Program Files\R\`.
- Pakker: shiny, bslib og testthat. Resten er base R. Commonmark følger med shiny.

## Arkitektur

| Fil/mappe | Rolle |
|---|---|
| `app.R` | Menu (bslib `page_navbar`) og kald af modul-servere. Hver `nav_panel` skal have et unikt `value` |
| `R/solvers_*.R` | Rene beregningsfunktioner uden Shiny. Returnerer `new_result()` |
| `R/mod_*.R` | Shiny-moduler: `xxx_ui(id)` og `xxx_server(id)` |
| `R/utils_input.R` | `parse_num`, `parse_vec`, `parse_int`, `parse_prob`, `make_fun`. Sikker evaluering med hvidliste (`SAFE_FUNS`) |
| `R/utils_format.R` | `fmt()` (tal som TeX), `fmt_txt()`, `frac_tex()`, `tpl()`-skabeloner og `to_tex()` (R-udtryk → TeX) |
| `R/utils_result.R` | `new_result`, `answer`, `step`, rendering, `safe_solve`, `bind_result`, `result_area` |
| `R/ui_helpers.R` | `calc_page`, `num_input`, `dist_param_inputs`, `opt_num`, `input_hint` |
| `R/notes.R` | Indlæser `notes/*.md`, beskytter matematik mod markdown, søgning, `formula_panel(ids)` |
| `notes/*.md` | Noter. Hvert afsnit skrives `## Titel {#id}`. Matematik med `$...$` og `$$...$$` |
| `www/` | KaTeX lokalt (`www/katex/`), `app.css` og `app.js` (KaTeX-rendering, øvetilstand, kopiér-knap, notefilter) |
| `tests/testthat/test-solvers.R` | 60 tests mod kendte værdier |

### Resultat-kontrakten

Alle solvers returnerer:

```r
new_result(
  answers = list(answer("P(X \\le 3)", 0.65), ...),  # label i TeX, tal
  steps   = list(step("Forklaring i tekst", "TeX-formel"), ...),
  code    = c("pbinom(3, 10, 0.3)"),                   # R-kode
  table   = data.frame(...),                           # valgfri
  plot    = function() { ... },                        # valgfri, base-R-grafik
  notes   = list("Faldgrube: ...")                     # valgfri
)
```

I et modul: `res <- reactive(safe_solve(...)) |> debounce(300)` og derefter `bind_result(output, res)`. UI'et laves med `calc_page(ns, inputs, note_ids = c(...))`.

### Konventioner og faldgruber

- **`tpl()`**: pladsholdere skrives med backticks, fx `tpl("P(X = `x`) = `v`", x = 3, v = 0.2)`. Tal formateres automatisk.
- **R's delvise matchning med `$`**: `P$m` matcher `P$mu`, hvis `m` ikke findes. Brug `P[["m"]]` til tjek af valgfrie felter. Det gav en fejl én gang.
- **Parametrisering følger bogen**, og oversættelsen til R sker i solveren:
  - Geometric(p) tæller forsøg: `dgeom(x - 1, p)`
  - Pascal(m, p) tæller forsøg: `dnbinom(x - m, m, p)`
  - Hypergeometric(b, r, k): `dhyper(x, b, r, k)`
  - N(μ, σ²) bruger **varians**: `pnorm(x, mu, sqrt(sigma2))`
  - Exponential og Gamma bruger rate λ
- Inputfelter er tekstfelter, så brøker og udtryk virker. Komma accepteres som decimaltegn i enkelttal. I lister kan `;` bruges som skilletegn.
- Brugerudtryk (fx f(x)) må kun bruge funktioner i `SAFE_FUNS`. Nye funktioner tilføjes dér, og gerne også i `to_tex()`.
- UI-tekst er på dansk, i sætningsbogstaver, uden versaler.
- Design: kvadreret papir med rød margenlinje, blæk-blå formler og dobbeltunderstreget svar. Kun systemfonte.

## Status: færdigt (kapitel 1–4)

| Menu | Side | Dækker |
|---|---|---|
| 1 Sandsynlighed | To hændelser | P(A), P(B) plus snit, forening, P(A\|B), P(B\|A), uafhængig eller disjunkt → alt andet, 2×2-tabel og tjek af uafhængighed |
| | Tre hændelser | Inklusion–eksklusion, P(ingen), P(præcis én), parvis og gensidig uafhængighed |
| | Total sandsynlighed og Bayes | Klassedeling, posterior-tabel, også givet Aᶜ |
| 2 Kombinatorik | | Ordnet/uordnet, med/uden tilbagelægning, multinomial |
| 3 Diskrete | Standardfordelinger | Bernoulli, Binomial, Geometric, Pascal, Hypergeometric, Poisson. =, ≤, <, ≥, > og intervaller, E, Var, tabel og plot |
| | Egen fordeling | Liste eller formel med ukendt c. E, Var, E[g(X)], fordelingen af g(X) og hændelser |
| 4 Kontinuerte | Standardfordelinger | Uniform, Exponential, Normal, Gamma. CDF, hale, interval, fraktil, P(X > s+t \| X > s) |
| | Egen tæthed | Find c, E, Var, F(x), interval, fraktil og median, E[g(X)] (numerisk integration) |
| | Transformation Y = g(X) | Med invers: f_Y via symbolsk h'(y) med `D()`. Uden invers: numerisk CDF-metode |
| Noter | | Søgbare noter for kapitel 1–4, inkl. R-oversigter |

## Mangler

### Nye kapitler (afventer den præcise pensumliste)

Sandsynlig rækkefølge ud fra kursusbeskrivelsen:

1. **Kap. 5 – To stokastiske variable**: simultan PMF/PDF-tabel → marginaler, betingede fordelinger, uafhængighed, E[XY], kovarians, korrelation, E[X\|Y], fordelingen af X + Y. Bivariat normal.
2. **Kap. 6 – Flere variable og grænser**: summer af variable, E og Var af summer, MGF, Markov- og Chebyshev-ulighed.
3. **Kap. 7 – Grænsesætninger**: store tals lov, CLT-approksimation med og uden kontinuitetskorrektion.
4. **Kap. 8 – Statistik**:
   - punktestimatorer, stikprøvemiddel og -varians, bias og MSE, MLE
   - konfidensintervaller: z, t, χ² for varians, andele
   - hypotesetest: z- og t-test (en og to stikprøver), p-værdier, fejl af type I og II, styrke
   - simpel lineær regression: estimater, residualer, R², forklaring af `lm()`-output
   - data kan indtastes/indsættes som liste; vis både håndregning og R (`t.test`, `lm` osv.)
5. **Kap. 11.2 – Markovkæder**: overgangsmatrix, n-trins-fordeling (Pⁿ), klassifikation af tilstande (kommunikerende klasser, rekurrent/transient, periode), stationær fordeling, absorptionssandsynligheder og forventet tid til absorption. Eventuelt et tilstandsdiagram.

### Kendte mangler og mulige forbedringer

- Blandede stokastiske variable (4.3) findes kun i noterne. Der er ingen beregner.
- Beta, χ², t og F bør tilføjes til kontinuerte fordelinger, når statistikdelen kommer.
- Plottet under "Egen fordeling" viser ikke-heltallige ticks på x-aksen.
- Transformation uden invers bruger et gitter på [-50, 50] ved uendelig støtte, og f_Y findes ved numerisk differentiation. Det er langsomt og kun omtrentligt.
- Kontinuerte fordelinger mangler P(a < X < b) givet betingelse og generel P(X > a \| X > b) med andre hændelser.
- Øvetilstanden kunne udvides til en quizfunktion: én opgave ad gangen med tilfældige tal og facit.
- Mørk tilstand mangler (kan spare batteri på OLED-skærme).
- Ingen `renv` endnu. Overvej det, så pakkeversionerne er låst inden eksamen.

## Arbejdsstil (til Claude Code)

- Kenan foretrækker **guidet opdagelse** frem for færdige løsninger, når målet er at lære. Spørg, om han selv vil prøve et trin, før du skriver det hele.
- Han kan lide **forklaringer i almindeligt sprog med konkrete eksempler og tabeller** frem for tæt symbolsk notation.
- Skriv tests med bogens løste opgaver som facit **før** eller sammen med ny solver-kode.
- Hold solvers fri for Shiny-afhængigheder, så de kan testes direkte.
- Tjek at intet nyt kræver internet.

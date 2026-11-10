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
- **Integraler, matrixprodukter og ligningssystemer må regnes i R/CAS**, hvis opstillingen vises (Ugeseddel 7). Hver beregner skal derfor altid vise det opstillede integral, den opstillede matrix eller det opstillede ligningssystem før resultatet.
- **Undtagelse:** står der "med alle relevante mellemregninger", skal udregningen laves i hånden (fx partiel integration). Værktøjet kan kun tjekke facit og vise trinene til afskrift.
- **"Find fordelingen af X"**: angiv standardfordelingen med alle parametre, ellers CDF'en (eller PMF/PDF) (Ugeseddel 7 og 9). Genkendelse af standardfordelinger skal derfor give navn og parametre i [IPSR]'s parametrisering.
- **R-kode skal ofte skrives på besvarelsen** (Monte Carlo, simulering). Koden, værktøjet viser, skal være kort og ren nok til at skrive af.
- Multiple choice med 10 udsagn er med i næsten alle sæt siden 2022 (8–10 point pr. opgave).

## Kursets pensum

Kilde: den foreløbige pensumliste på Ugeseddel 7, ugesedlerne 1–10 og de gamle eksamenssæt. **Den endelige pensumliste kommer i slutningen af kurset**, og så skal tabellen opdateres.

**Arbejdsregel indtil da:** et afsnit, der bruges i en opgave på en ugeseddel eller i et gammelt eksamenssæt, antages at være pensum. Alle ugesedler (inkl. opgaverne) og alle gamle eksamenssæt er pensum.

| [IPSR] | Afsnit | Status | Indhold |
|---|---|---|---|
| Kap. 1 | Hele kapitlet | Pensum | Mængdelære, aksiomer, inklusion/eksklusion, betinget sandsynlighed, uafhængighed, total sandsynlighed, Bayes |
| Kap. 2 | Kun s. 85–93 | Pensum | Kombinatorik |
| Kap. 3 | Hele kapitlet | Pensum | Diskrete variable, standardfordelinger, E, Var, funktioner af X |
| Kap. 4 | Alt undtagen 4.3 | Pensum | Kontinuerte variable, transformationssætningen, Uniform, Exponential, Normal, Gamma |
| Kap. 5 | Hele kapitlet, se undtagelser nedenfor | Pensum | Simultane fordelinger, marginaler, betingning, uafhængighed, kovarians, korrelation |
| Kap. 6 | **Delvist, afventer listen** | Antaget ud fra opgaverne | 6.1.1 Joint distributions and independence (min/maks og funktioner af mange uafhængige variable, Sætning A′), 6.1.2 Sums of random variables (Sætning B, Poisson-summer, tilfældige summer som Σ_{i=0}^{X} Yᵢ i Vinter 2020/21 Opg 10 og compound Poisson på Ugeseddel 8), 6.1.3 Moment generating functions (Ugeseddel 6 Øvelse B). Muligvis 6.2.2 Markov and Chebyshev inequalities, hvis de bruges til konsistens (Ugeseddel 10). Ingen opgaver bruger hidtil 6.1.4, 6.1.5, 6.2.1, 6.2.3–6.2.5 |
| Kap. 7 | **Delvist, afventer listen** | Antaget ud fra opgaverne | 7.1.1 Law of large numbers (Monte Carlo), 7.1.2 Central limit theorem (normalapproksimation, Ugeseddel 6 Øvelse D), 7.2.4 Convergence in distribution og 7.2.5 Convergence in probability (Ugeseddel 10, Sætning C, konsistens) |
| Kap. 8 | Hele kapitlet | Pensum | Stikprøver, bias, MSE, konsistens, MLE, konfidensintervaller, hypotesetest, p-værdi, styrke, χ² og t, simpel lineær regression |
| Kap. 11 | Kun 11.2 | Pensum | Diskret-tids Markovkæder |
| *Introduktion til R* (J. L. Jensen) | s. 2–5, 11–13, 15–17, 19–20 | Pensum | Grundlæggende R, fordelinger, simulering |

**Ikke pensum** (byg ikke beregnere eller noter til det):

- 4.3 Blandede stokastiske variable (mixed random variables, deltafunktionen). Siden "Total sandsynlighed og Bayes med fordelinger" (kap. 1) er ikke 4.3: den bruger loven om total sandsynlighed med fordelinger som komponenter.
- Theorem 5.1
- Afsnit 5.3.2 (Bivariate normal distribution)

### Ugesedlernes ekstra sætninger (ikke i [IPSR])

Disse er pensum og skal stå i noterne (`notes/*.md`) uden [IPSR]-linje, men med henvisning til ugesedlen, fx "*Ugeseddel 2, Sætning A.*". Mellemregninger, der bruger dem, skal nævne dem ved navn.

Lavet 3.11.2026: alle ti har et noteafsnit (Sætning 1.2′ og A i kap. 1, Theorem 4.1′, Γ-funktionen og Median i kap. 4, Uafhængighed generelt og Sætning A′ i kap. 5, Sætning B og C i den nye `notes/06-summer-og-graenser.md`, Analyse i værktøjerne). I koden nævnes de med `sheet_ref(key)` fra `R/book_refs.R` (`SHEET_REFS`), fx "(Ugeseddel 6, Theorem 4.1′)". Bruges i Transformation (Theorem 4.1′), medianen under Egen tæthed, uafhængighed under Simultan tæthed (f = g(x)h(y)) og kovarians med fordelinger (Sætning A′, E[f(X)g(Y)] = E[f(X)]E[g(Y)], E[Xⁿ] = n!/λⁿ). Nye beregnere, der bruger en af sætningerne, skal også kalde `sheet_ref`. Theorem 5.1 (Jacobi-metoden) og 5.3.2 findes ikke i koden eller noterne.

| Sætning | Ugeseddel | Indhold |
|---|---|---|
| Sætning 1.2′ | 2 | Distributiv lov for uendeligt mange mængder |
| Sætning A | 2 | Hændelser dannet af *forskellige* grupper af uafhængige hændelser er uafhængige |
| Sætning A′ | 9 | Funktioner af *forskellige* grupper af uafhængige variable er uafhængige |
| Theorem 4.1′ | 6 | f_Y(y) = \|h′(y)\| f_X(h(y)) for y ∈ R_Y, ellers 0, når g er strengt monoton med invers h |
| Sætning B | 8 | X ~ Gamma(α₁, λ), Y ~ Gamma(α₂, λ) uafhængige ⇒ X + Y ~ Gamma(α₁ + α₂, λ). bX ~ Gamma(α, λ/b). Specielt er summen af to uafhængige Exp(λ) Gamma(2, λ) |
| Uafhængighed generelt | 8 | F_{X,Y} = F_X F_Y ⇔ P(X ∈ A, Y ∈ B) = P(X ∈ A)P(Y ∈ B) ⇔ E[f(X)g(Y)] = E[f(X)]E[g(Y)]. f_{X,Y}(x, y) = g(x)h(y) ⇒ uafhængige |
| Sætning C | 10 | Konvergens i sandsynlighed ⇒ konvergens i fordeling |
| Median | 4 og 7 | m med P(X ≥ m) ≥ ½ og P(X ≤ m) ≥ ½. Kan være ikke-entydig (fx Geometric) |
| Γ-funktionen | 7 | Γ(α + 1) = αΓ(α), Γ(n) = (n − 1)!, E[Xⁿ] = n!/λⁿ for X ~ Exp(λ) |
| Analyse | 1 | Geometrisk række (endelig og uendelig), eˣ = Σ xⁱ/i!, (1 + a/n)ⁿ → eᵃ, Σ i = n(n + 1)/2, eksponentialfunktionen vinder over potenser, log = naturlig logaritme |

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
| `app.R` | `page_navbar` med Start, menuen fra registret, Noter og øvetilstand. Skal sjældent ændres |
| `R/solvers_integration.R` | Symbolske stamfunktioner med **kun** reglerne fra Kiderlens "Overblik integrationsregler" (5 grundregler, (a)–(d), linearitet, partiel integration, substitution). Polynomier som koefficientvektorer, forenklende byggeklodser (`s_add`, `s_mul` …). Resultatet tjekkes altid med `D()` ("gør prøve"); fejler prøven, vises ingen stamfunktion |
| `R/registry.R` | **Register over hele pensum.** Dele → kapitler → sider med opgavetyper (`qt()`). Menu, modul-servere og forsidens kort og søgning bygges herfra. Nyt kapitel eller ny side: tilføj en `reg_page(...)` her. Et kapitel uden sider vises på forsiden som "kommer" med `planned`-listen og skjules i menuen |
| `R/solvers_*.R` | Rene beregningsfunktioner uden Shiny. Returnerer `new_result()` |
| `R/mod_*.R` | Shiny-moduler: `xxx_ui(id)` og `xxx_server(id)` |
| `R/utils_input.R` | `parse_num`, `parse_vec`, `parse_int`, `parse_prob`, `make_fun`. Sikker evaluering med hvidliste (`SAFE_FUNS`) |
| `R/utils_format.R` | `fmt()` (tal som TeX), `fmt_txt()`, `frac_tex()`, `tpl()`-skabeloner og `to_tex()` (R-udtryk → TeX) |
| `R/utils_result.R` | `new_result`, `answer`, `step`, rendering, `safe_solve`, `bind_result`, `result_area` |
| `R/ui_helpers.R` | `calc_page`, `num_input`, `dist_param_inputs`, `opt_num`, `input_hint` |
| `R/book_refs.R` | Bogens engelske navne og afsnitsnumre (`BOOK_REFS`, `book_ref()`), brugt i mellemregningerne |
| `R/notes.R` | Indlæser `notes/*.md`, beskytter matematik mod markdown, søgning, `formula_panel(ids)` |
| `notes/*.md` | Noter. Hvert afsnit skrives `## Titel {#id}`. Matematik med `$...$` og `$$...$$` |
| `www/` | KaTeX lokalt (`www/katex/`), `app.css` og `app.js` (KaTeX-rendering, øvetilstand, kopiér-knap, notefilter) |
| `tests/testthat/test-solvers.R`, `test-mc.R` | Ca. 570 forventninger mod kendte værdier (bogen og gamle eksamenssæt). `test-mc.R` har multiple choice-opgaverne fra PLAN_multiple_choice.md afsnit 8 |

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
- **Matematik i tekst skrives altid med KaTeX**: i trinnenes tekst, noter, plotforklaringer og sidernes intro bruges `\(…\)` (fx `"Brug \(P(A \mid B) = P(A \cap B)/P(B)\)"`), aldrig `x^2`, `>=`, `exp(-2 * x)` eller `P(A ∩ B)` som almindelig tekst. Brugerens udtryk vises med `to_tex()`. Undtagelser: R-kode i noter om R, hjælpetekster der viser, hvad man skal taste (R-syntaks), feltnavne og valgmuligheder i menuer (kan ikke rendere KaTeX) samt tabelceller (Unicode). Gennemgået for hele projektet 9.10.2026.
- `to_tex()` skriver tal foran et udtryk uden prik (2x, −½ln(x)) og minus foran brøken (−rac{1}{2}).
- Inputfelter er tekstfelter, så brøker og udtryk virker. Komma accepteres som decimaltegn i enkelttal. I lister kan `;` bruges som skilletegn.
- Brugerudtryk (fx f(x)) må kun bruge funktioner i `SAFE_FUNS`. Nye funktioner tilføjes dér, og gerne også i `to_tex()`. Felterne regnes i `SAFE_ENV`, hvor `qt`, `pt` og `dt` er bundet til `stats` (registrets `qt()` skygger ellers). `qchisq`/`pchisq` og `qt`/`pt` er tilladte. Komma er kun decimaltegn i et felt uden parenteser, så `qchisq(0.975, 35)` og `choose(5,2)` virker. Tegn fra PDF (−, ×, ·, ≤, ≥, ≠, ², ³, ∼) oversættes af `norm_math()` (`MATH_CHARS`) og rettes i selve feltet af `app.js` (samme liste, capture-fase, så Shiny får den rettede værdi).
- UI-tekst er på dansk, i sætningsbogstaver, uden versaler.
- Design: kvadreret papir med rød margenlinje, blæk-blå formler og dobbeltunderstreget svar. Kun systemfonte. Se afsnittet "Visuelt design og brugervenlighed".

## Visuelt design og brugervenlighed

Værktøjet bruges under en 4-timers eksamen, med tidspres og nerver. Designet er derfor ikke pynt, men en del af funktionen: Kenan skal kunne finde den rigtige beregner, taste ind og aflæse og skrive svaret af uden at tænke over selve værktøjet. Det skal kunne bruges uden forklaring, og alt der læses skal være klart og tydeligt.

Principperne her bygger på HCI-kurset (uge 39, *Visual Design*, Elmqvist & Klokmose) og skal følges ved **al** ny UI.
De suppleres af Refactoring UI, *7 Practical Tips for Cheating at Design* (farve og vægt frem for størrelse, ingen grå tekst på farvet baggrund, færre rammer) og Anthony Hobday, *Visual design rules you can safely follow every time* (næsten-sort, mættede neutraler, alt flugter, indlejrede hjørner, alt bevidst valgt).

### Mentale modeller

Brugeren har allerede en mental model af faget: bogens kapitler, bogens notation og eksamensopgavernes formulering. Værktøjet skal passe til den model, ikke omvendt.

- Menuen følger bogens kapitler ("1 Sandsynlighed", "3 Diskrete" …). Nye kapitler følger samme mønster.
- Notation og parametre er **bogens** (N(μ, σ²) med varians, Geometric tæller forsøg). Afvigelser i R forklares i en note, men skjules aldrig.
- Sidetitler og feltnavne bruger de ord, eksamensopgaverne bruger: "simultan PMF", "grænsefordeling", "middelventetid".
- Papir-metaforen (kvadreret papir, rød margen, dobbeltunderstreget svar) signalerer "sådan skal det se ud på din besvarelse". Den skal holdes konsekvent og ikke brydes af andre stilarter.

### Formidl hvad der er muligt, hvordan og hvad der sker

- Hver side har en kort intro (én til to sætninger), der siger, hvilken opgavetype den løser.
- Alle felter har et fornuftigt eksempel udfyldt, så siden viser et resultat med det samme, og man kan se, hvad inputtet skal være.
- Fejl vises i klart dansk på resultatets plads ("Tjek input: …"), med hvad der er galt, og hvordan det rettes. Aldrig rå R-fejl.
- Resultater opdateres live. Der må ikke være skjult tilstand eller knapper, man skal huske at trykke på.
- Startsiden "Start" samler (1) opgavetype → side, (2) inputregler og (3) hvordan resultatet læses. Nye opgavetyper tilføjes som `qt()` i registret, så de dukker op i søgningen.

### Visuel organisering: grid og justering

- Layoutet er et grid: sidebar med input til venstre og papir med resultat til højre. Nye sider skal bruge `calc_page()`, så alle sider har samme struktur.
- **Alt skal flugte med noget andet.** Formler, tekst og tabeller starter på samme lodrette linje til højre for margenen.
- **Mål skal hænge matematisk sammen.** Brug en afstandsskala baseret på 4 px (4, 8, 12, 16, 24, 32). Papirets tern er 18 px. Nye afstande vælges fra skalaen, ikke efter øjemål.
- Brug CSS grid eller flexbox (`layout_columns()`), aldrig absolut positionering til layout.
- Alt i designet skal være bevidst valgt. Kan man ikke forklare, hvorfor et element har en bestemt størrelse, farve eller ramme, skal det fjernes eller rettes.

### Skala og visuelt hierarki

Øjet skal føres i denne rækkefølge: **svar → mellemregninger → plot → tabel → R-kode → formler**.

- **Højst tre tekststørrelser** på en side: stor (hovedsvaret), normal (formler, brødtekst, feltnavne) og lille (hints, tabelhoveder).
- Brug **farve og vægt frem for størrelse** til hierarki: blæk-blå til matematik og svar, halvfed til overskrifter, dæmpet grå til hjælpetekst.
- Hovedsvaret er det største og eneste dobbeltunderstregede element. Sekundære svar (E, Var, σ) er mindre.
- Kontrast bruges kun til at vise forskelle, der betyder noget: fremhævede søjler i plottet = hændelsen, rød margenlinje = advarsel eller fejl.

### Farver

Paletten har seks farver. Nye farver kræver en god grund.

| Rolle | Farve | Bruges til |
|---|---|---|
| Blæk | `#1F3A8A` | Matematik, svar, links, fremhævede søjler |
| Margen-rød | `#C73E48` | Margenlinjen, advarsler, fejl (kun opmærksomhed) |
| Tekst | `#1D2330` | Brødtekst (næsten-sort, ikke ren sort) |
| Dæmpet | `#5B6576` | Hints, tabelhoveder, trinnumre |
| Tern | `#E4EBF3` | Papirets gitter, tynde skillelinjer |
| Fyld | `#BFCBEA` | Skraveret areal, ikke-fremhævede søjler |

- **Det skal virke i sort-hvid.** Information må aldrig ligge i farve alene. Fremhævede søjler er også mørkere, fejl har teksten "Tjek input:", og hændelser står også i tekst.
- Tag hensyn til farveblindhed: undgå rød/grøn som eneste forskel og rød/blå tæt på hinanden i plots.
- Næsten-sort og næsten-hvid i stedet for ren sort og ren hvid. Neutrale farver har et strejf af blå (mættede neutraler), så de passer til blækket.
- **Ingen grå tekst på farvet baggrund.** Tekst på papiret har hvid baggrund bag sig, så gitteret ikke forstyrrer læsningen.
- Kontrast til tekst skal være mindst 4.5:1 (WCAG AA), også for hints.

### Gestalt og balance

- **Nærhed**: et svar og dets label står sammen. Input, der hører sammen (a og b, s og t), står på samme linje via `layout_columns()`.
- **Lighed**: alle svar ser ens ud, alle trin ser ens ud, alle tabeller ser ens ud på tværs af sider.
- **Indramning**: papiret rammer resultatet ind, og sidebaren rammer input ind. Der skal ikke bruges flere rammer end det.
- **Brug færre rammer.** Adskil med luft og baggrund før linjer. Tabeller bør kun have vandrette linjer.
- Balance: asymmetrisk (smal inputkolonne, bred resultatkolonne) er bevidst og skal bevares.
- Hjørner skal indlejres korrekt: et indre element har mindre radius end det ydre (ydre radius = indre radius + afstand).

### Læsbarhed til afskrift

- Formler vises i KaTeX i fuld størrelse, venstrestillet, med ét trin pr. linje, så de kan skrives af i hånden linje for linje.
- Hvert trin har formel → indsatte tal → resultat, i den rækkefølge.
- Tal har højst 6 betydende cifre, tabular-nums, og brøker vises, når de er eksakte.
- Lange formler må scrolle vandret inde i deres egen boks, men siden selv må aldrig scrolle vandret.

### Eksamensforhold

- Siden skal kunne bruges med tastatur alene (tab mellem felter, synligt fokus).
- Ingen animationer eller tunge effekter (batteri).
- Siden skal være læsbar på en 13" laptop i 100 % zoom uden at scrolle for at se hovedsvaret.

### Kendte designproblemer i den nuværende version

Løst 29.9.2026 (se tokens øverst i `www/app.css`):

- ✓ Tre tekststørrelser: `--fs-lg` (hovedsvar, sidetitler), `--fs-md`, `--fs-sm`. KaTeX står i 1.1em, fordi dens x-højde er lavere end systemfontens.
- ✓ Kun hovedsvaret er stort og dobbeltunderstreget (`answer-main`). Solveren kan vælge hovedsvaret med `res$main`, fx f_Y(y) under Transformation. Med `res$main <- 0` er der intet hovedsvar, og alle svar vises ens i et gitter (bruges under To hændelser, hvor opgaven kan spørge om hvad som helst).
- ✓ Tabeller har kun vandrette linjer.
- ✓ Startsiden "Start" har (1) opgavetype → side med filter, (2) inputregler, (3) sådan læses resultatet. `input_hint` er kortet ned til én linje med henvisning dertil.
- ✓ Heltals-ticks under "Egen fordeling".
- ✓ Afstande følger 4 px-skalaen (`--s1` … `--s8`). Papirets margen og tekststart ligger på ternene (36 px og 54 px).
- ✓ Rød er fjernet fra plots. Markeringer er tykke og næsten-sorte (`COL_MARK`), så de kan skelnes fra blå i gråtoner.
- ✓ Kun paletfarver i CSS og plots (`#F3F6FA`, `#DCE4EE` og `#4A5568` er fjernet). Færre rammer: ingen venstrekanter på hjælpebokse og plotforklaringer.
- ✓ Kopiér-knappen ligger i flowet over koden i stedet for at være absolut positioneret.

Løst 2.10.2026:

- ✓ Menulinjen fylder én række: kort titel "Eksamensberegner" og "Øvetilstand" som lille afkrydsning. Det giver ca. 45 px mere plads til hovedsvaret. Med kapitel 6–8 blev linjen for lang (3.11.2026): menupunkterne står nu i `--fs-sm` med 4 px indre margen på hver side og ingen gap, titlen har 8 px margen. Undermenuerne har normal størrelse.
- ✓ Ingen ydre ramme om beregnersiderne. Kun én tynd linje mellem input og papir, så papiret er den eneste ramme om resultatet.
- ✓ Feltnavne står tæt på deres felt (4 px), med 16 px mellem felterne.
- ✓ Menuen har ét punkt pr. kapitel ("1 Sandsynlighed", "2 Kombinatorik", "3 Diskrete" …) i stedet for dele som "1–2 Sandsynlighed". Et kapitel med én side er et direkte link. Det korte menunavn sættes med `menu =` i `reg_chapter()`. Delene i `PARTS` bruges kun til at gruppere kortene på forsiden.

Stadig åbent:

- "Tegn plot" er en knap, man skal trykke på. Den er bevidst (plottet er valgfrit og koster strøm), men strider mod "ingen knapper man skal huske".
- Valgfrie felter under "Hændelser og betingelser" og "Symbolske parametre" har kun eksempler som placeholder, ikke udfyldte værdier. Udfyldte værdier ville ændre resultatet uden at brugeren kan se hvorfor, fordi sektionerne er lukkede.

### Principper fra gennemgangen af siderne (oktober 2026)

Siderne gennemgås én ad gangen med Kenan. Det, der blev besluttet på "To hændelser", gælder for alle sider:

1. **Intet hovedsvar, når opgaven kan spørge om flere ting.** Sæt `res$main <- 0`, så alle svar står ens i et gitter øverst. Hovedsvar med dobbelt understregning bruges kun, hvor der er ét oplagt svar.
2. **Alle typiske eksamensspørgsmål som svar**, ikke kun inde i mellemregningerne (fx P(ingen), P(præcis én), P(Bᵢ | Aᶜ)). Korte svarnavne, så de ikke knækker i gitteret.
3. **Feltnavne siger præcis, hvad der tastes**, fx `P(A ∪ B) =` og `P(A ∩ B)` med mellemrum.
4. **Fleksibelt input**, hvor eksamen giver forskellige kombinationer (rækker med "+ Tilføj oplysning" og ×).
5. **Tabeller med ord i cellerne og en kort forklaring** (`res$table_caption`), fx "begge: P(A ∩ B) = 0.1" og "Prior P(Bᵢ)". Ingen HTML i celler (de escapes); brug Unicode som ᶜ og ᵢ.
7. **Spørgsmål som rækker.** Siden giver kun det, der altid skal bruges (fx E og Var). Resten tilføjes med "+ Tilføj spørgsmål" (`question_rows_ui`), så siden aldrig viser svar, opgaven ikke spørger om. Svarnavne bruger brugerens udtryk (E[X²], ikke E[g(X)]).
6. **Henvisninger til [IPSR]** (= Pishro-Nik) i mellemregninger (`book_ref("total")` → "([IPSR] Law of total probability)") og øverst i hvert noteafsnit ("*[IPSR] Law of total probability.*"). Brug bogens egne engelske navne, så Kenan kan søge på dem. Definitions-/afsnitsnumre skrives kun på, når de er tjekket mod Kenans pensum: feltet `nr` i `R/book_refs.R` (tomt indtil da). I brugervendt tekst skrives "[IPSR]", ikke "bogen".

### Gennemgang side for side: fremgangsmåde og status

Fra oktober 2026 gennemgås værktøjet én side ad gangen, så det passer til Kenans niveau og måde at arbejde på. Fremgangsmåde for hver side:

1. Kør appen og tag et screenshot af hele siden (1366 × 768, som en 13" laptop). Læs også solveren og modulet.
2. Skriv en kort tabel til Kenan: observation → forslag, med nummererede punkter. Ret åbenlyse fejl med det samme (fx rå HTML i en tabel), men spørg før større ændringer.
3. Kenan svarer punkt for punkt i almindeligt sprog. Han kommer ofte med egne idéer (plus-knap, tabel med ord i cellerne); de vejer tungere end forslagene.
4. Skriv tests først (de fejler), så koden, så tests igen.
5. Kør appen, tjek ændringen med et screenshot, og send det til Kenan med en kort før/efter-beskrivelse.
6. Opdater CLAUDE.md (statustabellen og principperne), commit og push til `main`.
7. Forklar begreber, Kenan ikke forstår, med en konkret tabel med tal (fx 2×2-tabellen med "begge, kun A, kun B, ingen"), og overvej om forklaringen også skal stå på siden.

| Side | Status |
|---|---|
| 1 Sandsynlighed → To hændelser | ✓ Gennemgået med Kenan (alle seks principper kommer herfra) |
| 1 → Tre hændelser, Endeligt udfaldsrum, Total sandsynlighed og Bayes, Blanding | ✓ Principperne overført af Claude. Kenan har endnu ikke prøvet dem |
| 2 Kombinatorik | Næste |
| 5 To variable (4 sider) | Bygget af Claude 23.10.2026 efter principperne (intet hovedsvar, spørgsmål som rækker, [IPSR]-henvisninger). Kenan har endnu ikke gennemgået dem |
| 3 Diskrete (3 sider) | ✓ Gennemgået med Kenan 2.10.2026: tabel som standard, spørgsmål som rækker ("+ Tilføj spørgsmål", komponent `question_rows_ui/_server` i `R/ui_helpers.R`), intet hovedsvar, svarnavne med funktionen (E[X²]), begrundelse for modellen, [IPSR]-henvisninger, interval med < eller ≤, Cov(U, V) |
| 4 Kontinuerte (3 sider) | ✓ Gennemgået med Kenan 2.10.2026: formler tjekket mod bogen, variansens definition E[(X − μ)²] i noter og trin, σ = √σ² ved standardisering, modelbegrundelse (`CONT_MODEL_WHY`), [IPSR]-henvisninger, interval med < eller ≤ (`interval_row_ui`), spørgsmål som rækker på Egen tæthed, X som standardfordeling på Transformation (`cont_density_expr`), f_Y(y) først |
| Værktøjer (Simulering, Hurtige opslag), Start, Noter | ✓ Gennemgået med Kenan 2.10.2026: simulering i to trin (`solve_mc_two_stage`, Vinter 2024/25), R-koden åben under svaret (`res$code_first`), sætning om store tals lov (`lln_step`), N = 100 000 som standard, eksamensformuleringer i søgningen, kapitel med én side har titlen som link, integration og simulering flyttet til `notes/09-vaerktoejer.md`, kun den aktive side understreget i menuen |

### Bogen og henvisninger

- **Bogen ligger i projektmappen** som `[IPSR] Probability, Statistics and Random Processes.pdf`, kun lokalt (`*.pdf` står i `.gitignore`, så den kommer ikke på GitHub). Lokalt kan teksten trækkes ud med `pdftotext -layout` (følger med Git for Windows) og søges i, fx efter "Theorem 4.1" eller "Example 4.9". I cloud-miljøet er probabilitycourse.com blokeret.
- **Bogens ord bruges i teksten**: "range" \(R_X = \{x \mid f_X(x) > 0\}\) ([IPSR] 4.1.1), ikke "støtte". "Continuous random variable with PDF …", "random variable with the following PMF".
- Bogen kaldes **[IPSR]** i al tekst, Kenan ser.
- **Pensum står i afsnittet "Kursets pensum" øverst** (opdateret 3.11.2026 ud fra Ugeseddel 7's foreløbige liste og ugesedlerne 1–10). Kapitel 6 og 7 er kun delvist pensum, og den endelige liste kommer i slutningen af kurset.
- Henvisningerne bruger bogens afsnitsnumre og engelske navne, fx "[IPSR] 1.4.2 Law of total probability" og "[IPSR] 2.1.3 Unordered sampling without replacement: combinations". Numrene følger bogens afsnitsinddeling som i onlineudgaven (1.2 Review of set theory, 1.3 Random experiments and probabilities, 1.4 Conditional probability, 2.1 Counting, 3.1 Basic concepts, 3.2 More about discrete random variables, 4.1 Continuous random variables, 4.2 Special distributions). Definitionsnumre (fx "Definition 3.2") bruges ikke, fordi Claude ikke kan se dem.
- De står samlet i `R/book_refs.R` (`name` + `nr`, bruges af `book_ref()` i mellemregningerne for kapitel 1 og 2) og som "*[IPSR] …*"-linjen øverst i hvert noteafsnit i `notes/*.md`. Noteafsnit, der ikke er fra bogen (Kiderlens integrationsregler, simulering), har ingen [IPSR]-linje.
- Afviger Kenans udgave, rettes numrene i `R/book_refs.R` og i noternes "*[IPSR] …*"-linjer.
- Kenan nævnte selv "eksempel 1.10" (konsekvenser af aksiomerne), så den henvisning er fra bogen og står som "[IPSR] eksempel 1.10".

### Udviklingsmiljø i skyen (til Claude)

R er ikke installeret i cloud-containeren fra start. Sådan kan appen køres og ses:

```bash
apt-get install -y r-base-core r-cran-shiny r-cran-bslib r-cran-testthat   # ca. 5 min
LANG=C.UTF-8 LC_ALL=C.UTF-8 Rscript -e 'testthat::test_dir("tests/testthat")'
LANG=C.UTF-8 LC_ALL=C.UTF-8 nohup Rscript -e 'shiny::runApp(port=8765, launch.browser=FALSE)' &
```

- **`LANG=C.UTF-8` er nødvendig.** Uden den vises ≥, æ og ∪ som `<U+2265>` i menuer og feltnavne. Det er en fejl i miljøet, ikke i koden.
- Screenshots: Playwright fra `$(npm root -g)/playwright` med Chromium i `/opt/pw-browsers`. Gå til en side med `document.querySelector('a[data-value="two"]').click()`. Selectize-felter sættes med `$('#id')[0].selectize.setValue(...)`, almindelige `<select>` med `page.selectOption`.
- Stop appen med en gemt PID, ikke `pkill -f runApp`: mønsteret rammer også den shell, der kører kommandoen.
- Shiny genindlæser ikke `app.R` og `R/` af sig selv, så genstart appen efter ændringer. CSS i `www/` kræver kun en ny side.

### Tjekliste før en UI-ændring committes

1. Har siden en intro, eksempelværdier og en klar fejlbesked?
2. Højst tre tekststørrelser, og kun paletfarver?
3. Flugter alt, og følger afstande 4 px-skalaen?
4. Virker den i gråtoner (tjek med browserens emulering af farveblindhed/gråtoner)?
5. Er hovedsvaret synligt uden at scrolle på en laptopskærm?
6. Ingen ny afhængighed af internettet?
7. Tag et screenshot og se efter: kan man på 3 sekunder se, hvad svaret er, og hvordan man kom frem til det?

## Status: færdigt (kapitel 1–5, dele af 6–8)

Ca. 175 forventninger i `tests/testthat/test-solvers.R`, mange med facit fra de gamle eksamenssæt. Punkt A1–A14 under "Mangler" er implementeret.

| Menu | Side | Dækker |
|---|---|---|
| Start | | Opgavetype → side (filter), inputregler, sådan læses resultatet |
| 1 Sandsynlighed | To hændelser | Oplysninger som rækker med "+ Tilføj oplysning" og × (P(A), P(B), P(Aᶜ), P(Bᶜ), snit, forening, P(A\|B), P(B\|A), P(A\|Bᶜ), P(B\|Aᶜ), ingen, kun A, kun B, præcis én, uafhængig, disjunkt). Hver oplysning er en ligning i de fire felter a, b, c, d (`solve_two_facts`); uafhængighed løses som andengradsligning. P(A), P(B) og én mere bruger de korte trin i `solve_two_events`. Alle sandsynligheder i et gitter uden hovedsvar (`res$main <- 0`), 2×2-tabel med "begge/kun A/kun B/ingen" i cellerne |
| | Tre hændelser | Inklusion–eksklusion. Svar i gitter: P(mindst én), P(ingen), P(præcis én), P(alle tre), P(præcis to), P(mindst to). Parvis og gensidig uafhængighed |
| | Endeligt udfaldsrum | Terninger/mønter (`expand.grid`), hændelser i x1, x2, … og s, uafhængighed og betinget uafhængighed, brøker. Svar i gitter |
| | Total sandsynlighed og Bayes | Klassedeling. Svar i gitter: P(A), P(Bᵢ \| A), P(Aᶜ), P(Bᵢ \| Aᶜ) med trin for begge. Tabel med prior, likelihood, gren og posterior |
| | Blanding og Bayes med fordelinger | 2–4 komponenter med hver sin fordeling, P(a ≤ X ≤ b), posterior, E og Var |
| 2 Kombinatorik | | Ordnet/uordnet, med/uden tilbagelægning, multinomial |
| 3 Diskrete | Standardfordelinger | Bernoulli, Binomial, Geometric, Pascal, Hypergeometric, Poisson. =, ≤, <, ≥, >, interval med < eller ≤ ved hver grænse, diskret fraktil, E, Var, tabel, PMF- og CDF-plot. Første trin er en begrundelse for modellen (`DISC_MODEL_WHY`), som eksamen beder om |
| | Diskret variabel med given PMF | Tabel (standard), formel med c eller trappe-CDF, hver med egne felter. Altid E, Var, σ. Spørgsmål som rækker: P(A), P(A \| B), E[g(X)] og Var(g(X)), fordelingen af Y = g(X). Intet hovedsvar |
| | To uafhængige variable | Marginaler som tabel (standard) eller standardfordeling. Altid E og Var af X og Y og den simultane tabel med marginaler og forklaring. Spørgsmål som rækker: P(A), P(A \| B), fordelingen af Z = g(X, Y), Cov(U, V) (regnereglen vises, når U og V er lineære) |
| 4 Kontinuerte | Standardfordelinger | Uniform, Exponential, Normal, Gamma. CDF, hale, interval, fraktil, P(X > s+t \| X > s), f(x) |
| | Kontinuert variabel med given PDF | Tæthed eller CDF som input. c, E, Var, F(x) som formel ved genkendelse, eksakte svar som e^{−8} − e^{−20}, P(A \| B), symbolske parametre med testværdi |
| | Transformation Y = g(X) | Monotone stykker automatisk, f_Y(y) som færdigt udtryk med "0 ellers", R_Y, F_Y, genkendelse af standardfordeling. Den inverse findes symbolsk, når x kun står ét sted i g (isoleringen vises trin for trin), og f_X(h(y))·\|h'(y)\| forenkles med potensreglerne (e^{a ln b} = b^a). Parametre som λ må stå som navn, også i standardfordelingens felter (`lambda`), og får selv en testværdi (3). Øvelse A: X ~ Exp(λ), Y = e^{2X} − 1 giver λ/2 (y + 1)^{−λ/2 − 1}. Mellemregningerne følger [IPSR] Example 4.9 og Theorem 4.1 (Kenan, 9.10.2026): 1. R_Y, 2. g' og monotoni ud fra fortegnet af g', 3. x₁ = g⁻¹(y) isoleret og forenklet (e^{−2y}) og tjek af støtten, 4. f_X(x₁)/|g'(x₁)| forenklet i x₁ (3x₁²·2x₁ = 6x₁³), 5. udtrykt i y med netop de potensregler, der blev brugt, 6. svar med "0 ellers" og standardfordeling med [IPSR] 4.2.x. LOTUS står til sidst som valgfri kontrol med eksakte brøker. Afleveringsopgave 7 (3x², Y = −½ ln X → Exp(6)) er test |
| Simulering | | Monte Carlo for E[g(X)], i to trin (Y givet X) og integraler. Seed, SE, store tals lov som sætning, eksakt værdi, R-koden åben under svaret |
| Lommeregner (Værktøjer) | | Lokal "Wolfram Alpha" i base R (`solve_cas`, `R/solvers_cas.R`): forenkl og gang ud (symbolsk motor, `SYMV$expand`), beregn værdi eksakt, differentiér n gange (D() + forenkling), integrér (genbruger Integraler), løs ligning (isolering trin for trin med `sym_inverse(start = …)` og numerisk med fortegnsskift/uniroot på et søgeinterval), sum Σ (endelig eksakt, uendelig med delsummer), grænseværdi (numerisk, med note om at vise den i hånden) og plot. Alt tjekkes numerisk. Hver funktion har sit eget plot. Kun brøker foldes til tal (`as_num`), så ln(4)/2 forbliver eksakt. Tre eksempler pr. kategori (`CAS_EXAMPLE_SETS`, `CAS_EXAMPLE_ABOUT`): skift af kategori viser det første, "Vis et andet eksempel" skifter. Uendelige summer stopper, når leddene er ~0 og R giver ∞/∞ (fx 2^k/k!). Kenan, 9.10.2026 |
| Integraler (Værktøjer) | | Enkelt: ∫ₐᵇ f(x) dx med `solve_integral` og plot af arealet under grafen. Dobbelt: ∬_D f dA som itereret integral (dy dx eller dx dy), indre grænser som funktion af den ydre variabel, som på Kiderlens slides "Rumfangberegning ved brug af integraler". Indre og ydre integral symbolsk med `ms_integrate` (konstant, vⁿ, 1/v, e^{av}; den anden variabel er konstant), ellers numerisk. Altid tjek med `integrate()` to gange. Plot: området D med én fast værdi af den ydre variabel, og grafen af f over D (`persp`) med D på gulvet og lodrette streger. Skydere (ren R, ingen nye pakker) til at dreje og hælde grafen; plottet tegnes om uden at regne integralet om (`res$plot(view = …)`). Skyderen for fast x₀ med A(x₀) blev fjernet igen efter ønske fra Kenan (ikke relevant til eksamen). `res$plot_height` styrer plottets højde. Kenan, 9.10.2026 |
| Tegn mængde (Værktøjer) | | Mængden D (og evt. A) som uligheder i x og y, tegnet på et gitter (virker for alle uligheder), randkurverne med navn (`curve_label`), hjørner og skæringspunkter med koordinater (`region_corners`), D ∩ A mørkere, A's rand stiplet. Grænserne i begge rækkefølger og arealet i mellemregningerne. Plottet er svaret, så det vises med det samme øverst (`calc_page(plot_open = TRUE)`, ingen "Tegn plot"-knap). Valget "x og y er hele tal" tegner heltalspunkterne som prikker (`solve_draw_lattice`) og giver |D|, R_X, R_Y, y-værdierne for hver x og P(A) = |D ∩ A|/|D| ([IPSR] 5.1.6 Problem 9). `R/solvers_tegn.R`, modulet i `R/mod_integraler.R`. Kenan, 23.10.2026 |
| Multiple choice-tjek (Værktøjer) | | Efter `PLAN_multiple_choice.md`. Scenarie og påstande som tekstfelter (påstande én pr. linje med "nr:", i stedet for `question_rows_ui`, fordi 10 linjer skrives hurtigere sådan). `R/solvers_mc.R` (præfiks `mc_`): scenarie-parser (fordelinger med [IPSR]'s parametre, pmf/pdf/cdf, `tabel`, afledte variable, `uafhængige:`, `parameter … > 0 / i (0, 1) / heltal >= 1 / stor`), egne fordelingsobjekter (`mc_build_rv`), motorer i rækkefølgen opremsning (`mc_enum_world`) → analytisk (`mc_E_exact`: linearitet, momenter, faktorisering, én eller to kontinuerte ved integration; `mc_P_exact`: uafhængige hændelser, normal-lineær, `mc_iv_prob`) → simulering med batch-SE (`mc_sim_world`). Fordelingspåstande (`mc_dist_claim`: opremsning, normal-lineær, χ², momenter, CDF i 9 punkter, KS ved simulering), prædikater (`uafh`, `samme`, `kontinuert`, `diskret`, `R()`), `mean_n` med eksakt fordeling for Poisson, Normal og Gamma. Dommen `mc_verdict` med z = 4 og δ fra decimaltal på en ren tal-side. Notation: inde i `P()` er `\|` "givet", "eller"/"og" skrives som ord (bliver til `\|\|`/`&&`). Tidsforbrug målt 3.11.2026 på Kenans laptop: V22/23 Opg 6 på 0.4 s, en simuleret `mean_n`-påstand for fire n på ca. 2.5 s. Afrunding (3.11.2026, Ugeseddel 9 Øvelse A, E[z^{2S − n}]): punkter med sandsynlighed rundet til 0 gemmes i `rv$dropped`; er g enorm dér, eller er en side ikke endelig, kaster `mc_numfail()`, og kombinationen springes over i stedet for at blive et falsk modeksempel. Noter: `notes/10-multiple-choice.md` |
| Hurtige opslag | | Φ(x), Φ⁻¹(p), (n k), mindste n, fordelinger i R. Stamfunktion og ∫ g(x) dx er flyttet til Integraler |
| 5 To variable | Simultan PMF (tabel) | Under felterne står en lille tabel "Sådan skrives en betingelse" (==, !=, &, \|, c*(betingelse)). Tre indtastninger: punkt valgt tilfældigt fra en mængde C (kun betingelsen, punkterne findes ved at prøve heltal fra −30 til 30, `find_int_support`, p = 1/\|C\|, [IPSR] 5.1.6 Problem 9), formel (værdierne af x og y må stå tomme og findes selv) og tabel (én række pr. x, `?` for ukendte celler, som udfyldes ud fra marginalerne én ligning ad gangen, `fill_joint`) eller formel i x og y med c. Altid marginaler i tabellen, E, Var, Cov(X, Y) og uafhængighed (modeksempel i én celle). Spørgsmål som rækker (`joint_questions`, deles med "To uafhængige variable"): P(A), P(A \| B), betinget PMF og E[X \| Y = y], E[g] og Var(g), Cov og ρ med regnereglen for lineære U og V, fordelingen af Z, simultan PMF for (Z, W), uafhængighed af to hændelser |
| | Simultan tæthed | f(x, y) og et område skrevet som på eksamen (`0 <= y <= x <= 1`, komma = og). `R/solvers_omraade.R` isolerer den indre variabel i hver ulighed (`sym_inverse`), finder hvor grænserne skærer og deler området op i stykker (`region_pieces`), i begge rækkefølger. c fra ∬ f = 1, f_X og f_Y symbolsk som cases (genkender Uniform/Exp/Normal/Gamma), uafhængighed (rektangel og produkt, ellers et pænt punkt uden for D). Spørgsmål: P(A) og P(A \| B) med skitse af D ∩ A, E[g], Var(g), Cov, ρ, betinget tæthed med eksakt nævner (e^{x−1}/(1 − e^{−1})) og betinget middelværdi. Itererede integraler symbolsk (`iter_integral`, ganger ud ved behov), altid tjekket med integrate() |
| | Kovarians og varians af summer | Kendte Var(X), Var(Y), Cov(X, Y): regnereglerne for lineære U og V. Uafhængige fordelinger (X, Y og evt. Z): også polynomier som X − Y², via momenterne E[Xᵏ] (`mp_of`, `mp_expect`). Cov, Var(U), Var(V), ρ og fortegn, E[U], E[V] |
| | Betinget forventning og total varians | X følger en standardfordeling, Y \| X = x en fordeling med parametre i x. E[Y \| X], Var(Y \| X), E[Y] og Var(Y) med loven om total forventning og total varians (`solve_total_var`) |
| 6 Flere variable | Min, maks og summer | Tre opgaver: min eller max af uafhængige Exponential, Geometric eller Uniform(0, θ) (`solve_minmax`), med parametre som tal eller navne (lambda1 → λ₁) og "n ens variable" med n som navn. Min af Exp → Exp(Σλ), min af Geometric → Geometric(1 − Π(1 − pᵢ)), ellers F_Y som produkt og E[Y] numerisk. Summer med genkendt fordeling (`solve_sum`, Sætning B, Poisson-, Binomial-, Normal- og Pascal-summer). Tilfældige summer Σ_{i=0 eller 1}^{N} Yᵢ (`solve_random_sum`, E og Var med total forventning og varians). Afleveringsopgave 9, V19/20 Opg 9, V22/23 Opg 8, V20/21 Opg 10 er tests |
| 7 Grænser | Normalapproksimation (CLT) | S = X₁ + … + Xₙ eller X̄ (`solve_clt`): eksakt værdi, når fordelingen af summen kendes (`sum_dist`), CLT og CLT med kontinuitetskorrektion side om side, < omskrives til ≤ for heltallige S. Plot med normalkurve og eksakt PMF. Mindste n så X̄ er højst ε fra μ (`solve_min_n_mean`; `solve_min_n` er Hurtige opslag). Poisson(500), Poisson(3000), Poisson(200) og S18 Opg 6 er tests |
| 8 Inferens | Konfidensinterval og test | Tre tilfælde fra [IPSR] 8.4.3 (normal med ukendt σ² → t, kendt σ² → z, stor stikprøve → z) og andel p (`solve_mean_test`). Data eller x̄, s², n. Model, estimater, KI med fortolkning, H₀/H₁ (≠, >, <), W, acceptområde, konklusion i ord, p-værdi med forklaring, α forklaret, sammenhæng med KI. `stats::qt`/`stats::pt` skal bruges, fordi registrets `qt()` skygger. R-koden giver t.test(). V17/18 Opg 5, S19 Opg 6, S21 Opg 7, S24 Opg 7, V21/22 Opg 4 er tests. Varians σ² (10.11.2026, [IPSR] 8.3.3 Problem 14): KI for σ² og σ med χ²-fraktilerne i bogens notation (arealet til højre), `solve_var_ci`, kun interval |
| | Pivot og konfidensinterval for θ | Pivotmetoden fra [IPSR] 8.3.2 (`solve_pivot`, `R/solvers_pivot.R`): Xᵢ ~ N(aθ, bθ²) (Q = cX̄/θ − k ~ N(0, 1), c = √(n/b), k = ac), N(aθ, σ²) med kendt σ² og Exponential(θ) (θΣXᵢ ~ Gamma(n, 1), γ_{p,n} med arealet p til højre). Fordelingen af X̄, Q, hvorfor Q er en pivot, interval for Q, isolering af θ (reciprokke vender ulighederne; ubegrænset opad når k ≤ z), formlen med z_{α/2} som på eksamen, tal med data eller x̄, og test af H₀: θ = θ₀ med intervallet. Vinter 2024/25 Opg 5 er test (10.11.2026) |
| | Estimatorer og MLE | Lineære estimatorer Σ aᵢXᵢ skrevet i x1…xn, S eller xbar (`solve_estimator`): E, bias, Var og MSE symbolsk i parameteren (\hat{λ} osv.), sammenligning af to estimatorer. MLE med lukkede formler for standardfordelingerne (`MLE_CLOSED`), også fra n og x̄ alene, og for en egen f(x; theta) (`solve_mle`): ℓ(θ), ℓ′(θ) skrevet ud med logaritmereglerne (`log_expand`), numerisk maksimum, plot af ℓ, og isolering af θ ved én observation (S24 Opg 5.3: −1/ln 0.91 − 1). S24 Opg 6 og V23/24 Opg 7 er tests Opdateret efter Ugeseddel 10 (3.11.2026): n må være et bogstav, og estimatorer i xbar, S, xbar^2 og s2 regnes symbolsk (`solve_estimator_sym`: koefficienter med D(), E[X̄²] = Var/n + μ², E[S²] = σ², bias tjekket numerisk, MSE og konsistens for lineære). Feltet "Parameter der estimeres" (fx mu^2, [IPSR] 8.6 Problem 2 med bonus X̄² − S²/n). MLE for egen tæthed samler ℓ over observationerne (`mle_aggregate`: n·led og Σ-symboler), skriver L(θ) for data (`mle_L_tex`, fx θ⁴(1 − θ)⁹), ℓ og ℓ′ for et generelt n, og isolerer θ (sym_inverse eller to potenser, `mle_two_power`), fx −n/Σ ln xᵢ, Σxᵢ/n og √(Σxᵢ²/n). Konfidensinterval-siden giver også s som svar. Fremgangsmåde for MLE (6.11.2026, Afleveringsopgave 10): observationerne er valgfrie for egen tæthed; uden data vises trinene for et generelt n (L(θ) samlet med `mle_L_general_tex`, fx θ^{Σxᵢ}e^{−nθ}/∏xᵢ!, ℓ, ℓ′ = 0, θ̂, ℓ″ med fortegnstjek på eksempeldata i `mle_custom_core`), og opskriften står som note. a/θ + c/(1 − θ) = 0 isoleres (`mle_odds`, Geometric → 1/x̄), og Σxᵢ/n skrives også som x̄. "Tegn plot" skjules generelt, når resultatet ikke har et plot (`output$has_plot` i `bind_result`) |
| Noter | | Søgbare noter for kapitel 1–8 (uden 4.3; `notes/06-summer-og-graenser.md` og `notes/08-inferens.md`) og et sidste afsnit "Værktøjer: integration og simulering" (ikke fra [IPSR]) |

Filer tilføjet siden arkitekturtabellen: `R/solvers_symbolsk.R` (symbolsk invers `sym_inverse`, forenkling `sym_fY` med monomier og potensregler, variablen sættes med `with_var("x_1", …)`, brugte regler i `SYMV$rules`, parametre som symboler `auto_consts` og `split_params`; funktionsnavne med præfiks `slin_`, fordi `lin_of` findes i integrationsfilen), `R/utils_dists.R` (fordelinger samlet, `make_fun_vars`, `event_intervals`), `R/solvers_genkend.R` (genkendelse og lukkede former), `R/mod_dist_picker.R`, `R/mod_nye.R` (Start og de nye sider), `R/solvers_{opslag,simulering,blanding,to_variable,udfaldsrum}.R`. Kapitel 5: `R/solvers_omraade.R` (områder og itererede integraler), `R/solvers_simultan_kont.R`, `R/solvers_simultan_disk.R`, `R/solvers_kovarians.R`, `R/mod_kap5.R` og `notes/05-to-variable.md`. Screenshots uden Playwright: Chrome headless styres med DevTools-protokollen fra Node 24 (indbygget WebSocket), se fremgangsmåden i samtalen 23.10.2026. `answer()` har `exact_tex` og `rel`. Nye svar tilføjes sidst i listen, fordi tests finder svar ud fra placering.

## Mangler

Prioriteringen bygger på en gennemgang af de gamle eksamenssæt fra vinter 2017/18 til sommer 2026 (18 sæt). Hyppigheden angiver, hvor ofte opgavetypen forekommer.

### A. Forbedringer til kapitel 1–4 (prioriteret)

Groft skønnet hører 35–40 % af eksamensspørgsmålene til kapitel 1–4. Værktøjet løser cirka 60 % af dem helt, cirka 25 % delvist og cirka 15 % slet ikke.

| # | Forbedring | Hyppighed | Eksamenseksempler | Idé til løsning |
|---|---|---|---|---|
| 1 | **Transformation: færdigt symbolsk udtryk for f_Y(y)** i stedet for f_X(h(y))·\|h'(y)\|, med værdimængden R_Y og "0 ellers" | Næsten hvert sæt | Y = e^{2X} med X ~ Exp(3) (17/18), Y = −log X (2019), Y = 1 + 1/X (21/22), Y = −log(X³) (24/25) | Sæt h(y) ind i f-udtrykket med `substitute()`/`do.call(substitute, ...)`, gang med `abs(D(h, "y"))`, vis med `to_tex()`. Vis også udtrykket for F_Y(y) |
| 2 | **Genkend standardfordeling** for resultatet af en transformation | Mange transformationsopgaver spørger "har Y en kendt standardfordeling?" | −log X er Exp(4) (2019), \|X\| (2025), ⌈X⌉ er Geometric (2023, 2026) | Sammenlign f_Y numerisk med Exp, Gamma, Uniform og Normal (tilpas parametre via E og Var), og foreslå et match |
| 3 | **Simulering / Monte Carlo** med R-kode | Næsten hvert sæt siden 2019 | E[sin X] med X ~ Exp(2) (18/19), E[e^{X₁}] med Poisson(1) (2019), ∫₀^{1.5} log(1 + sin x) dx (22/23), E og Var af 4\|sin X\| (23/24), Y \| X ~ N(x, 1) (2024), ∫₋₂³ x√(x+2) dx (24/25), ∫₁³ eˣ/√x dx (2026) | Ny side: vælg fordeling (eller Uniform(a, b) til integraler), skriv g(x) og N, og få R-kode, resultat, sammenligning med den eksakte værdi (via `integrate`) og en forklaring af store tals lov. Til integraler: ∫ₐᵇ g(x) dx = (b − a)·E[g(U)] |
| 4 | **Fordeling givet som CDF** | Ca. hvert andet sæt | F(x) = x³ (19/20), trappe-CDF (2020), F(x) = (x³ + x − 2)/8 (2021), (1 + x⁻³)⁻² (2023), F(y) = y² (24/25), F(x) = x³/8 (2026) | Kontinuert: differentiér med `D()` og giv resultatet videre til "Egen tæthed". Diskret trappe-CDF: indtast springpunkter og værdier, og find PMF'en som springene |
| 5 | **Betingede sandsynligheder for egen fordeling** | Ofte | P(X > 3/4 \| X > 1/2) for 4x³ (2019), P(X > 4/5 \| X > 1/2) (19/20), P(X = x \| X > 0) (2023), P(X ≤ 1 \| X ≥ 1) (2026) | Tilføj felt "betingelse" i Egen fordeling og Egen tæthed: P(A \| B) = P(A ∩ B)/P(B), med hændelser skrevet som betingelser i x |
| 6 | **Mindste n / diskret fraktil** | Nogle gange | Mindste antal kast så P(mindst én sekser) ≥ 1/2 (18/19), mindste n så 100 < E[e^{ΣXᵢ}] (2020) | Ny forespørgsel "find mindste x med P(X ≤ x) ≥ q", og en lille "mindste n"-løser for 1 − (1 − p)ⁿ ≥ q og lignende |
| 7 | **Blandingsfordelinger** | Nogle gange | Mønt → Uniform(0, 5) eller Uniform(0, 10), og P(krone \| 4 ≤ X ≤ 7) (23/24) | Udvid Bayes-siden, så likelihood kan beregnes som en interval-sandsynlighed fra en valgt fordeling. Evt. beregner til blandet tæthed |
| 8 | **Symbolske parametre** (λ, α, θ) | Ofte | Median for (α − 1)x^{−α} (21/22), E[e^{λU}] (2022), E[X/Y] for alle θ (2024) | Kan ikke løses fuldt i base R. Minimum: lad parametre stå som navne i udtryk (fx `lambda`) med en testværdi, så det symbolske svar kan tjekkes numerisk. Vis afledte og substituerede udtryk symbolsk, hvor `D()` kan |
| 9 | **Hændelser for to uafhængige variable** med givne marginaler | Ofte (overlapper kap. 5) | P(X < 2, Y > 1), P({X < 1} ∪ {Y > 0}), P(X = 1 \| X + Y ≥ 0) (2017/18, 2018), P(Y = 2 \| X + Y = 2) med Poisson og Geometric (19/20) | Indtil kap. 5 findes: kombinér to PMF'er under antagelse af uafhængighed til en simultan tabel, og løs hændelser i x og y. Bliver en del af kap. 5-modulet |
| 10 | **Hændelser på et endeligt udfaldsrum** (terninger, mønter) | 2024, 2025 | A = lige første kast, B = sum ≥ 10, betinget uafhængighed givet ens øjne | Side hvor udfaldsrummet genereres (fx `expand.grid(1:6, 1:6)`), hændelser skrives som betingelser, og P, uafhængighed og betinget uafhængighed tælles op |
| 11 | **f(x) som tal** for kontinuerte standardfordelinger | Lejlighedsvis | PDF i et punkt (bogens egen lommeregner har det) | Tilføj answer("f_X(x)", D$d(x, P)) i `solve_cont()` |
| 12 | **CDF-plot** ved siden af PMF/PDF | Pædagogisk | Forskellen på < og ≤ for diskrete variable | `par(mfrow = c(1, 2))` i plot-funktionerne. Diskret: `type = "s"` eller `stepfun()`. Kontinuert: kurve af `D$p` |
| 13 | **Stikprøve / simulering af standardfordelinger** | Pædagogisk, læringsmål om R | Sammenlign stikprøvegennemsnit med E[X] | Del af punkt 3 |
| 14 | **Tjek af eksakte integraler** | Nogle gange | ∫₀^{π/2} x sin x dx (18/19), ∫₁ˣ u ln u du (20/21) | Numerisk kontrol med `integrate()`. Selve delvis integration skal stadig laves i hånden, men værktøjet kan vise facit og en huskeregel for delvis integration i noterne |

### B. Nye kapitler (afventer den præcise pensumliste)

Hyppighed er ud fra de gamle eksamenssæt. ✓ = lavet (kapitel 5: 23.10.2026, kapitel 6–8: 3.11.2026).

| Prioritet | Emne | Hyppighed | Opgavetyper, der skal dækkes |
|---|---|---|---|
| 1 ✓ | **Kap. 5 – To diskrete variable (simultan PMF-tabel)** | Hvert sæt | Indtast tabel → marginaler, P(hændelse), betinget PMF P_{X\|Y}, uafhængighed, E[g(X, Y)], Cov, korrelation, fordelingen af Z = g(X, Y) som ny tabel (fx Z = \|X\|, Z = \|X\| + Y, Z = Y/X), udfyld manglende celler ud fra marginaler |
| 2 | **Markovkæder (11.2)** | Hvert sæt, ofte 2–3 spørgsmål | Matrix eller diagram → n-trins-sandsynligheder (Pⁿ) med og uden startfordeling, klasser, rekurrent/transient, periode, irreducibel, stationær fordeling og entydighed, grænsefordeling, absorptionssandsynligheder, forventet tid til absorption, middelventetid/mean return time (1/πᵢ), P(X₀ \| X₂) via Bayes, kæden Yₙ = X₂ₙ (P²) |
| 3 ✓ | **Kap. 5 – To kontinuerte variable** | Næsten hvert sæt | Simultan tæthed på et område (fx 0 < y < x < 1) → marginaler, uafhængighed, E[XY], P(område) som dobbeltintegral med skitse af integrationsområdet, betinget tæthed |
| 4 ✓ | **Kovarians-regneregler** | Ofte | Cov(aX + bY, cX + dY + e) ud fra Var og Cov, Cov(X + Y, X − Y), Cov(V, W) med kvadrater |
| 5 ✓ | **Kap. 8 – t-test og konfidensintervaller** | Hvert sæt | Data eller (x̄, s², n) → t-test (to- og ensidet), p-værdi, konfidensinterval, forklaring af signifikansniveau og konfidensinterval i ord. z-test for andele og store stikprøver |
| 6 ✓ | **Kap. 8 – Estimatorer** | Hvert sæt | Bias, varians, MSE for lineære estimatorer, sammenligning af to estimatorer, MLE (diskret PMF med θ og data, kontinuert tæthed), log-likelihood |
| 7 | **Kap. 8 – Simpel lineær regression** | Næsten hvert sæt | Data → β̂₀, β̂₁, forudsigelse ved given x, MSE(β̂₁) = σ²/Sxx, R² (coefficient of determination), `lm()`-output |
| 8 | **Kap. 8 – Test med én observation og kritisk værdi** | Ofte | Find c så α = 0.05, styrke, for Exp, χ², egne tætheder og N |
| 9 ✓ | **Betinget forventning og varians** | Nogle gange | X \| Y ~ N(y, 1) → Var(X) via lov om total varians, E[Z] for Z \| X ~ Uniform(0, x) |
| 10 (min/maks ✓, ⌈X⌉ mangler) | **Min/maks og ⌈X⌉** | Nogle gange | Min af eksponentielle, maks af to eksponentielle, min af geometriske |
| 11 ✓ | **Multiple choice-tjek** (se `PLAN_multiple_choice.md`, lavet 3.11.2026; modeksempeljagt for "gælder altid" og Markovkæde-udsagn mangler og bygges med Markovkæde-modulet) | Ofte (8 point pr. opgave) | Noter med typiske udsagn og fælder: χ²- og t-fordeling ud fra normalfordelte, lineære kombinationer af normalfordelte, Poisson-summer, P(A ∪ B) ≠ P(A)P(B) osv. |
| 12 | **χ², t og F** som kontinuerte fordelinger | Følger af 5–8 | Fraktiler og halesandsynligheder, R-oversættelse |
| 13 ✓ | **Kap. 6 – Summer og tilfældige summer** | Nogle gange | Summer af uafhængige Poisson, Binomial, Gamma og Normal (Sætning B) med genkendt fordeling. Tilfældige summer V = Σ_{i=0}^{X} Yᵢ: E[V] = E[antal led]·E[Y] (Vinter 2020/21 Opg 10, compound Poisson på Ugeseddel 8) |
| 14 | **Kap. 6 – Moment-genererende funktion** | Sjældent | M_X(r) for standardfordelingerne, tjek af M′(0) = E[X] og M″(0) = E[X²] (Ugeseddel 6 Øvelse B) |
| 15 ✓ | **Kap. 7 – Normalapproksimation (CLT)** | Ofte | Poisson(500) mellem 490 og 510 (22/23), mindst 3050 uheld med Poisson(3000) (20/21), 180 eller færre med Poisson(200) (2022), n så X̄ er højst 0.4 fra μ med 95 % sikkerhed (2018). Vis eksakt værdi og normalapproksimation side om side, med og uden kontinuitetskorrektion |
| 16 | **Kap. 7 – Store tals lov og konvergens som tekst** | Ofte, ofte i multiple choice | Sætning om store tals lov (findes som `lln_step`), konvergens i sandsynlighed og fordeling, konsistens af en estimator (Ugeseddel 10, udfordringen om λ̂ = (n − 1)/(n X̄)) |

### Gamle eksamensopgaver fordelt på emner (til tests)

Når en ny beregner bygges, lægges mindst to af opgaverne herfra ind i `tests/testthat/` med facit. V = vinter, S = sommer.

| Emne | Opgaver |
|---|---|
| Kap. 1–2: hændelser, Bayes, terninger | V17/18 Opg 7, S19 Opg 1, S20 Opg 5, V21/22 Opg 3, S22 Opg 2, S23 Opg 1, S24 Opg 2, V24/25 Opg 2, S25 Opg 2 og 4 |
| Kap. 3: diskrete og standardfordelinger | V17/18 Opg 1, S18 Opg 1–2, V18/19 Opg 8, V19/20 Opg 1 og 4, S20 Opg 3–4, V22/23 Opg 1, V23/24 Opg 1, S24 Opg 1, V24/25 Opg 1, S25 Opg 1, S26 Opg 2–3 |
| Kap. 4: kontinuerte og transformationer | V17/18 Opg 3, S18 Opg 3, V18/19 Opg 2, S19 Opg 5, V19/20 Opg 2, S20 Opg 1, V20/21 Opg 4, S21 Opg 2 og 5, V21/22 Opg 2 og 11, S22 Opg 5, S23 Opg 3 og 8, V24/25 Opg 8, S25 Opg 11, S26 Opg 1, 5 og 10 |
| Kap. 5: to variable, kovarians | V17/18 Opg 2 og 8, V18/19 Opg 1, S19 Opg 2, V19/20 Opg 3, S20 Opg 1.4–1.5 og 2, V20/21 Opg 1 og 11, S21 Opg 1 og 9, V21/22 Opg 1 og 10, S22 Opg 1, 6 og 11, V22/23 Opg 2, 4 og 8, V23/24 Opg 2, 4, 5 og 10, S24 Opg 3, 5 og 10, V24/25 Opg 4, 9 og 11, S25 Opg 5–6, S26 Opg 4 |
| Kap. 6–7: summer, min/maks, CLT | V19/20 Opg 9, S20 Opg 9, V20/21 Opg 6 og 10, V21/22 Opg 9–10, S22 Opg 3–4, V22/23 Opg 1 og 8 |
| Simulering og Monte Carlo | V18/19 Opg 2.2, S19 Opg 7.2, V20/21 Opg 2, V22/23 Opg 3, V23/24 Opg 3, S24 Opg 10, V24/25 Opg 6, S25 Opg 3, S26 Opg 6 |
| Kap. 8: estimatorer og MLE | V17/18 Opg 4, S18 Opg 6, V18/19 Opg 6, S19 Opg 7.1, V19/20 Opg 6–7, S20 Opg 7.1, V20/21 Opg 8, S21 Opg 7, V21/22 Opg 5, S22 Opg 8, S23 Opg 5, V23/24 Opg 7.1, S24 Opg 5.3 og 6, S26 Opg 7.1 og 8 |
| Kap. 8: konfidensintervaller og test | S18 Opg 5, V18/19 Opg 7, S19 Opg 6, V19/20 Opg 5, S20 Opg 7.2, V20/21 Opg 9, S21 Opg 7.2, V21/22 Opg 4 og 6, S22 Opg 7, V22/23 Opg 5, S23 Opg 6, V23/24 Opg 7.2, S24 Opg 7, S25 Opg 7, S26 Opg 7.2 |
| Kap. 8: lineær regression | S20 Opg 6, V20/21 Opg 7, S22 Opg 9, V22/23 Opg 7, V23/24 Opg 8, S25 Opg 8 |
| 11.2 Markovkæder | V17/18 Opg 5–6, S18 Opg 7, V18/19 Opg 4–5, S19 Opg 8, V19/20 Opg 8, S20 Opg 8, V20/21 Opg 5, S21 Opg 8, V21/22 Opg 7–8, S22 Opg 10, V22/23 Opg 9, S23 Opg 7, V23/24 Opg 9, S24 Opg 8–9, V24/25 Opg 10, S25 Opg 9–10, S26 Opg 9 |
| Multiple choice | V22/23 Opg 6, S23 Opg 4, V23/24 Opg 6, S24 Opg 8, V24/25 Opg 3, 5 og 7, S25 Opg 4, 5 og 10, S26 Opg 3 og 5 |

### C. Tekniske forbedringer

- Plottet under "Diskret variabel med given PMF" viser ikke-heltallige ticks på x-aksen.
- Transformation uden invers bruger et gitter på [-50, 50] ved uendelig støtte, og f_Y findes ved numerisk differentiation. Det er langsomt og kun omtrentligt. Ikke-monotone g (Y = X², Y = \|X\|) bør deles op i monotone stykker symbolsk.
- `renv` bør låse pakkeversionerne inden eksamen.
- Mørk tilstand mangler (kan spare batteri på OLED-skærme).
- Øvetilstanden kunne udvides til en quiz: én opgave ad gangen fra de gamle eksamenssæt, med facit.
- En "Eksamen"-side, der linker hver gammel opgavetype til den beregner, der løser den (opslag: "simultan tabel → side X").
- `start_windows.bat` finder Rscript under `C:\Program Files\R\`. Den nye version skal ligge i repoet.

## Arbejdsstil (til Claude Code)

- Arbejd direkte på `main` og push dertil. Der skal ikke laves feature-grene eller pull requests, medmindre Kenan beder om det.
- Kenan foretrækker **guidet opdagelse** frem for færdige løsninger, når målet er at lære. Spørg, om han selv vil prøve et trin, før du skriver det hele. Når han beder om en ændring af værktøjet, så lav den, og forklar bagefter.
- Han svarer hellere i fritekst end i spørgeskemaer med knapper. Stil spørgsmål som en nummereret liste i almindelig tekst.
- Han arbejder på sin egen computer med `git pull` på `main` og genstarter selv appen. Mind ham om at genstarte og opdatere browseren (Ctrl+F5), når `app.R` eller `R/` er ændret.
- Han kan lide **forklaringer i almindeligt sprog med konkrete eksempler og tabeller** frem for tæt symbolsk notation.
- Skriv tests med bogens løste opgaver som facit **før** eller sammen med ny solver-kode.
- Hold solvers fri for Shiny-afhængigheder, så de kan testes direkte.
- Tjek at intet nyt kræver internet.
- Følg afsnittet "Visuelt design og brugervenlighed" ved alle UI-ændringer, og gennemgå tjeklisten før commit.
- Brug de gamle eksamenssæt som testcases: læg opgavens facit ind i `tests/testthat/`, når en ny beregner bygges.
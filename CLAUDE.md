# Eksamensberegner – projektoversigt

## Hvad er værktøjet?

En lokal R Shiny-app til kurset **Introduktion til sandsynlighedsteori og statistik** (Aarhus Universitet, efterår 2026, Markus Kiderlen). Lærebog: Pishro-Nik, *Introduction to Probability, Statistics and Random Processes*.

Den bruges som **lommeregner og opslagsværk til eksamen**, og til at øve undervejs i kurset. Til hver opgavetype giver den:

- svaret, som eksakt brøk når det er muligt, og dobbeltunderstreget
- mellemregningerne i rækkefølge (formel → indsatte tal → resultat), skrevet så de kan skrives af i hånden
- R-kode, der giver samme resultat (bruges også til statistiklaboratoriet)
- de relevante formler og definitioner fra noterne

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

Kilde: **Kiderlens endelige pensumliste af 27.11.2026** (`Pensum.pdf` i Kenans kursusmappe, ikke i repoet). Listen angiver sidetal i den trykte bog. Kenans PDF af [IPSR] (onlineudgaven, 1007 sider) har andre sidetal, så sidetallene er oversat til afsnit og eksempler ud fra indholdet (28.12.2026). Grænser, der ligger midt i et afsnit, kan være en side forskudt.

| [IPSR] | Pensum | Ikke pensum |
|---|---|---|
| Kap. 1 | Hele kapitlet | |
| Kap. 2 | Trykte s. 85–93 = 2.1.1 Ordered sampling with replacement til og med Example 2.10 (multinomialkoefficienter): ordnet med og uden tilbagelægning, kombinationer, binomial- og multinomialkoefficienter | Resten, bl.a. 2.1.4 Unordered sampling with replacement (stars and bars, Theorem 2.1) |
| Kap. 3 | Hele kapitlet | Hypergeometric distribution (trykte s. 121–122) |
| Kap. 4 | Hele kapitlet: kontinuerte variable, Uniform, Exponential, Normal, Gamma, Theorem 4.1 (transformationssætningen for strengt monoton g) | Theorem 4.2 (g stykkevis monoton, sum over stykkerne) og 4.3 (blandede variable) |
| Kap. 5 | Hele kapitlet med undtagelserne til højre. Fra 5.1.5 kun *Expectation for Independent Random Variables* (E[XY] = EX·EY, E[g(X)h(Y)] = E[g(X)]E[h(Y)]). Fra 5.2.3 alt fra *Conditioning by Another Random Variable*: betinget PDF, CDF og sandsynlighed givet Y = y, E[X \| Y = y], betinget LOTUS, betinget varians, uafhængighed, Law of Total Probability, Law of Total Expectation og **Law of Total Variance (5.18)**. Fra 5.2.4 funktioner af to variable og **Theorem 5.2** (foldning) | Resten af 5.1.5 (E[X \| Y] som stokastisk variabel, iterated expectations og betinget varians for diskrete). Første del af 5.2.3 (trykte s. 265–268: betingning på en hændelse A for kontinuerte, til og med Example 5.20). *The Method of Transformations* i 5.2.4 (Theorem 5.1, Jacobi). 5.3.2 Bivariate normal |
| Kap. 6 | 6.1.1 Joint distributions and independence, 6.1.2 Sums of random variables | 6.1.3 MGF og resten af kapitlet, også 6.2 (Markov, Chebyshev) |
| Kap. 7 | 7.2.3 Different types of convergence, 7.2.4 Convergence in distribution, 7.2.5 Convergence in probability. **Store tals lov og CLT er pensum via forelæsningerne** (står i 7.1.1–7.1.2) | Resten, bl.a. 7.2.6 Convergence in mean og 7.2.7 Almost sure convergence |
| Kap. 8 | Hele kapitlet, inkl. 8.5.5 Solved Problem 5 (MLE for regressionsmodellen) og 8.6 Exercises 23 og 24 | 8.4.5 Likelihood ratio tests |
| Kap. 11 | 11.2 hele afsnittet, inkl. mean return times i 11.2.6 (r_j = 1/π_j) | *Mean Return Times* i 11.2.5 (med førstetrinsanalyse, trykte s. 645–647). *Countably Infinite Markov Chains* (trykte s. 655–657). Eksemplerne fra sidste forelæsning: Adrian og Sophie kaster mønt og Gambler's ruin (11.5 Exercise 23) |
| *Introduktion til R* (J. L. Jensen) | s. 2–5, 11–13 (til og med boksen) og 15–17 | |

Desuden er pensum:

- **Alle ugesedler**, inkl. sætningerne og opgaverne på dem, og dokumentet "Bemærkninger" (Supplerende Noter på Brightspace). En opgave på en ugeseddel er pensum, selv om den bruger et afsnit, der ellers ikke er (fx 1.5 Øvelse 28 med hypergeometriske tal og 5.4 Øvelse 25 med total varians). Løs dem med pensums metoder.
- **Forelæsningerne**: store tals lov, CLT, en alternativ fortolkning af p-værdien, forskellen på stationær fordeling og grænsefordeling, binomial option pricing model og Monte Carlo-integration. Slides med sætninger ligger på Brightspace.
- **Supplerende noter** på kursushjemmesiden: *Matematiske redskaber og programmet R* og *Udvalgte store eksempler*.

Eksamensregler fra listen, som værktøjet skal passe til: hjælpemidler og computer tilladt, intet internet, ingen GAI hverken online eller offline. Resultater citeres med navn eller reference (fx "IPSR, Thm. 4.1", "uge 6, Thm 4.1′"). **Facit skal stå med to streger under og som decimaltal; to betydende cifre er nok** (0.34, 0.057). Integraler, matrixprodukter og ligningssystemer må regnes i et program, når de er opstillet først. Kræver opgaven R, giver det 0 point ikke at bruge R. Står der "alle relevante udregninger", skal de stå i besvarelsen.

**Ikke pensum** (byg ikke nye beregnere eller noter til det): alt i kolonnen "Ikke pensum" ovenfor. Ryddet op 28.12.2026: Hypergeometric er fjernet overalt (1.5 Øvelse 28 regnes med kombinationer), "Unordered, with replacement" er fjernet fra Kombinatorik, Transformation viser CDF-metoden for en ikke-monoton g i stedet for Theorem 4.2, Markovsidens middelventetid bruger 1/πⱼ (11.2.6) og kun førstetrinsanalyse, når kæden ikke er irreducibel, og Gambler's ruin er fjernet fra noterne. Siden "Total sandsynlighed og Bayes med fordelinger" (kap. 1) er ikke 4.3: den bruger loven om total sandsynlighed med fordelinger som komponenter.

### Kiderlens fremgangsmåde (følg den i mellemregninger, R-kode og noter)

Kenan lagde 24.11.2026 Kiderlens R-filer fra forelæsningerne og transskriberede tavlenoter i `Dokumenter/` (`3_21_Intro_R_edited.R`, `4_01_Monte_Carlo.R`, `8_32_coeff_of_var.R`, `11_01 Matrixprodukt.R`, `11_05 Eksempel_11_05.R`, `11_15 Eksempel_11_15.R`, `11_24 Gamblers_ruin.R`, `tavlenoter_statistik.md`). Værktøjet følger dem:

| Emne | Sådan gør Kiderlen | I værktøjet |
|---|---|---|
| Regression | `h_beta1 = cov(x, y) / var(x)`, `h_beta0 = mean(y) - h_beta1 * mean(x)`, r² = `cor(x, y)^2` | R-koden og trinnet for hældningen (s_xy/s_xx = cov(x, y)/var(x)), noten med tabellen var/cov/cor og de fire r²-eksempler |
| Transformation | Syv punkter (opsamlingens slide 12): R_X, tjek g, R_Y, h, h'(y), \|h'(y)\| f_X(h(y)), gør prøve. Ikke-monoton g: CDF-metoden i hånden | Trin 1–7 på siden Transformation Y = g(X) har samme numre |
| Monte Carlo | `X = runif(N, 0, 1)`, `Y = exp(X^2)`, `mean(Y)`. En sandsynlighed som `mean(X > 30)` | Simulering: X simuleres, `Y <- g(X)`, `mean(Y)` (store bogstaver) |
| Matrixpotens | `library(expm)`, `P %^% n`, `pi0 %*% (P %^% n)` med parentes. `P^2` og `P * P` er indgangsvise | Markovkæder: `pn_code()` og `library(expm)` øverst i koden |
| Stationær fordeling | A med søjlerne fra P minus 1 på diagonalen og en række 1-taller, `solve(A, b)`, prøve med `pi %*% P`, `1/pi` | `markov_stationary_code()` skriver A ud med tal (Ugeseddel 14, Eksempel 11.15) |
| Test | Acceptområde fra Φ(c) ≥ 1 − α, tommelfingerregler: z ved kendt σ² eller n > 50, t ved ukendt σ² | Noten `hypotesetest`, modellen "Large sample (n > 50)" |

Kiderlen skriver `=` i R-koden; værktøjet skriver `<-` (begge virker). Noterne bruger `=` i hans eksempler.

### Ugesedlernes ekstra sætninger (ikke i [IPSR])

Disse er pensum og skal stå i noterne (`notes/*.md`) uden [IPSR]-linje, men med henvisning til ugesedlen, fx "*Ugeseddel 2, Sætning A.*". Mellemregninger, der bruger dem, skal nævne dem ved navn.

Sætning D (Ugeseddel 12) og Sætning E og F (Ugeseddel 13) kom til 24.11.2026 med noteafsnit (`saetning-d` i kap. 8, `saetning-e` og `saetning-f` i kap. 11) og `sheet_ref` i regression (D) og Markovkæder (E ved vejens sandsynlighed, F ved klasserne). Lavet 3.11.2026: alle ti har et noteafsnit (Sætning 1.2′ og A i kap. 1, Theorem 4.1′, Γ-funktionen og Median i kap. 4, Uafhængighed generelt og Sætning A′ i kap. 5, Sætning B og C i den nye `notes/06-summer-og-graenser.md`, Analyse i værktøjerne). I koden nævnes de med `sheet_ref(key)` fra `R/book_refs.R` (`SHEET_REFS`), fx "(Ugeseddel 6, Theorem 4.1′)". Bruges i Transformation (Theorem 4.1′), medianen under Egen tæthed, uafhængighed under Simultan tæthed (f = g(x)h(y)) og kovarians med fordelinger (Sætning A′, E[f(X)g(Y)] = E[f(X)]E[g(Y)], E[Xⁿ] = n!/λⁿ). Nye beregnere, der bruger en af sætningerne, skal også kalde `sheet_ref`. Theorem 5.1 (Jacobi-metoden) og 5.3.2 findes ikke i koden eller noterne.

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
| Sætning D | 12 | Simpel lineær regression: β̂₁ og β̂₀ er normalfordelte og unbiased med Var(β̂₁) = σ²/Σ(xᵢ − x̄)² og Var(β̂₀) = Σxᵢ² σ²/(n Σ(xᵢ − x̄)²) |
| Sætning E | 13 | P(X₀ = i₀, …, Xₙ = iₙ) = P(X₀ = i₀) p_{i₀i₁} ⋯ p_{iₙ₋₁iₙ} |
| Sætning F | 13 | Endeligt tilstandsrum: i transient ⇔ der findes j med i → j men ikke j → i; i rekurrent ⇔ i → j medfører j → i; irreducibel ⇒ alle rekurrente |

## Kør og test

```r
# fra projektmappen
shiny::runApp(launch.browser = TRUE)
testthat::test_dir("tests/testthat")
```

- Brug **ikke** `source("app.R")`. Shiny indlæser kun `R/`-mappen automatisk ved `runApp()`.
- Kenan bruger kun Mac fra 21.12.2026: `start_mac.command` (dobbeltklik) starter appen. `start_windows.bat` beholdes til
  medstuderende på Windows; den finder selv Rscript (PATH, `C:\Program Files\R\` eller `%LOCALAPPDATA%\Programs\R\`).
- **Startfilerne installerer aldrig noget** (Kenan, 27.12.2026: til eksamen må de kun åbne programmet; mangler en pakke, må den hellere fejle). Installation sker kun med `setup_mac.command` / `setup_windows.bat`, som kører `setup.R` (installerer shiny og bslib, hvis de mangler; kan R ikke skrive i sin pakkemappe, bruges `R_LIBS_USER`). Guiden til medstuderende står øverst i `README.md`. testthat og lintr installeres kun til udvikling. `*.bat` har CRLF via `.gitattributes`. Startfilerne er holdt korte som de oprindelige (Kenan, 27.12.2026); `start_windows.bat` slår stadig `shiny.autoreload` til.
- Pakker: shiny, bslib og testthat. Resten er base R. Commonmark følger med shiny. `lintr` er kun til udvikling og er ikke installeret på Macen (21.12.2026).
- **Online til medstuderende (shinyapps.io):** Kun dér viser forsiden en bjælke med link til GitHub-repoet (`online_banner()` i `R/mod_start.R`: skjult i HTML, et lille script viser den straks, når adressen ender på .shinyapps.io; lokalt vises intet). `source("tools/deploy_shinyapps.R")` sender kun `app.R`, `R/`, `notes/` og `www/` inkl. billederne af eksamensopgaverne (`www/opgaver/`, 170 billeder og `opgaver.csv`, ca. 16 MB; Kenan valgte dem med 16.11.2026). PDF'erne (`Dokumenter/`, `EksamensætOpdelt/`) kommer aldrig med. Med `MED_OPGAVEBILLEDER <- FALSE` lades billederne ude, og siden Eksamenssæt henviser til Brightspace. Udgivet på https://kenan910.shinyapps.io/eksamensberegner/. Kræver `install.packages("rsconnect")` og `rsconnect::setAccountInfo(...)` én gang. Eksamensudgaven er stadig den lokale (intet internet til eksamen).

## Arkitektur

Shiny indlæser alle filer i `R/` (kun øverste niveau, i alfabetisk rækkefølge). Filnavnet siger, hvad filen er:

| Præfiks | Rolle |
|---|---|
| `solvers_kapN_*.R` | Beregningerne til én side i kapitel N. Rene funktioner uden Shiny, der returnerer `new_result()` |
| `solvers_vaerktoej_*.R` | Beregningerne til siderne under Værktøjer |
| `motor_*.R` | Fælles regnemaskineri uden egen side: bruges af flere solvers |
| `mod_*.R` | Shiny-sider: `mod_xxx_ui(id)` og `mod_xxx_server(id)` |
| `utils_*.R`, `ui_helpers.R` | Små fælles hjælpere |
| `registry.R`, `notes.R`, `book_refs.R` | Menuen, noterne og henvisningerne til [IPSR] |

| Fil/mappe | Rolle |
|---|---|
| `app.R` | `page_navbar` med Start, Pensum opgaver, menuen fra registret og Noter. Gør `EksamensætOpdelt/` tilgængelig som `eksamenssaet/` (PDF-linket). Skal sjældent ændres |
| `R/registry.R` | **Register over hele pensum.** Dele → kapitler → sider med opgavetyper (`qt()`). Menu, modul-servere og forsidens kort og søgning bygges herfra. Nyt kapitel eller ny side: tilføj en `reg_page(...)` her. Et kapitel uden sider vises på forsiden som "kommer" med `planned`-listen og skjules i menuen. Filen bruger modulernes funktioner, når den indlæses, så den skal ligge alfabetisk efter `mod_*.R` |
| `R/mod_start.R`, `R/mod_noter.R` | Startsiden (søgning, kapitelkort, inputregler) og siden Noter |
| `R/mod_eksamen.R`, `R/eksamen_vejledning.R` | Siden Eksamenssæt (menuen "Pensum opgaver" → Eksamenssæt): vælg vinter/sommer, år og opgave, se opgaven som billede fra PDF'en og vejledningen (side, felter, spørgsmål, tip, facit) med knapperne "Gå til siden" og "Udfyld siden for mig" (`exGoto`, `exFill` i `www/app.js`). Vejledningen står som data i `EKSAMEN_VEJLEDNING` (`ex_opg` med `graense`/`haand` for begrænsninger, `ex_del(.side, …)`, `ex_q`); feltnavnene hentes fra sidernes egen UI. Billederne ligger i `www/opgaver/` (på GitHub siden 21.12.2026, PDF'erne er det ikke). De blev klippet ud af `EksamensætOpdelt/` med et Python-værktøj, som blev fjernet 21.12.2026, fordi der ikke kommer flere sæt (det ligger i git-historikken, commit `a37429a`). `ex_image_ui` og `ex_guide_ui` bruges også af siden Ugesedler |
| `R/mod_ugesedler.R`, `R/ugeseddel_vejledning.R` | Siden Ugesedler ("Pensum opgaver" → Ugesedler): vælg uge og opgave (grupperet i Del 1, Del 2 og afleveringsopgaven). [IPSR]'s og ugesedlernes opgaver står skrevet med KaTeX (`ug_tekst`, engelsk som i bogen, dansk som på ugesedlen), Venn-diagrammer som SVG (`venn_svg`). Data i `UGESEDDEL_VEJLEDNING`: `ug_opg(kilde, titel, tekst, ex_del(...), fra_seddel, note, svar, graense, haand)` og `ug_eks(saet, opg)` for eksamensopgaver (billede og vejledning fra `EKSAMEN_VEJLEDNING`). Tekster er rå strenge `r"(...)"`, så backslash ikke fordobles. Ugens udfordring er udeladt |
| `R/mod_kap1_2.R`, `mod_kap3_4.R`, `mod_kap5.R`, `mod_kap6_8.R`, `mod_kap11.R` | Siderne i kapitlerne |
| `R/mod_vaerktoej_*.R` | Siderne under Værktøjer: `cas` (Lommeregner), `integraler` (Integraler og Tegn mængde), `mc` (Multiple choice-tjek), `opslag` (Hurtige opslag) og `simulering` |
| `R/solvers_find_parameter.R`, `R/mod_find_parameter.R` | Boksen "Find λ / p from the problem text" på de to sider Special distributions. Regnereglerne står som data i `FIND_PARAMETER` (valg, felter, formel, trin, kontrol), og modulet bygger valgliste og felter ud fra tabellen. Ændrer kun sidens felt ved tryk på knappen |
| `R/mod_dist_picker.R` | Undermodul: vælg en fordeling med parametre (`dist_picker_ui/_server`). `letters = TRUE` tillader bogstaver i felterne (kun Kovarians) |
| `R/motor_symbolsk.R` | Symbolsk regning: invers (`sym_inverse`), forenkling med monomier og potensregler (`ms_of`, `ms_tex`, `sym_fY`), parametre som symboler (`auto_consts`, `split_params`). Variablen sættes med `with_var("x_1", …)`, brugte regler står i `SYMV$rules`. Funktionsnavne med præfiks `slin_`, fordi `lin_of` findes i `motor_integration.R` |
| `R/motor_integration.R` | Symbolske stamfunktioner med **kun** reglerne fra Kiderlens "Overblik integrationsregler" (5 grundregler, (a)–(d), linearitet, partiel integration, substitution). Polynomier som koefficientvektorer, forenklende byggeklodser (`s_add`, `s_mul` …). Resultatet tjekkes altid med `D()` ("gør prøve"); fejler prøven, vises ingen stamfunktion |
| `R/motor_genkend.R` | Genkender en tæthed som standardfordeling (`recognize_density`) og finder pæne lukkede former (`fit_closed_form`) |
| `R/motor_omraade.R` | Områder i planen skrevet som uligheder (`region_atoms`, `region_pieces`) og itererede integraler (`iter_integral`, `ms_integrate`) |
| `R/motor_rationel.R` | Eksakt symbolsk regning i én parameter (fx p) i base R: heltalspolynomier (`ip_*`), polynomier med brøkkoefficienter (`rp_*`), brøker af polynomier (`rf_*`), determinanter med Bareiss, `rp_solve` (Cramer), forkortning (pseudo-rester) og faktorisering (pᵏ, rationale rødder). Bruges af Markovkæder, når matricen indeholder parameteren (`markov_sym`) |
| `R/motor_polynomier.R` | Polynomier i flere stokastiske variable og deres middelværdi ud fra momenterne (`mp_of`, `mp_expect`) |
| `R/motor_parametre.R` | Parametre som bogstaver (λ, 2*lambda, 1/theta): læsning (`read_dist`), polynomier med negative potenser (`lp_*`: værdi, TeX med (1 − p) og (b − a) uden for, R-kode), betingelser, tilfældige gyldige værdier og feltet "Value of the parameter" |
| `R/motor_lotus.R` | LOTUS for en standardfordeling: `exact_expect`, `mc_lotus` (integral eller sum med formler og R-kode), `def_integral_hand` (bestemt integral med stamfunktion og grænser), `lotus_r_code` (tjekkode uden simulering), `num_exact_tex` (brøk eller ln 2, π … kun når det genkendes sikkert) |
| `R/motor_total_forventning.R` | Loven om total forventning og total varians i hånden (`tv_derivation`: trin a–e, foldet varians, tjekkode), `expect_hand` (linearitet, ellers LOTUS med stamfunktion, ellers numerisk med besked). Bruges af Total varians og Simulation i to trin |
| `R/motor_mc_kode.R` | Læser Monte Carlo-kode uden at køre den (`mck_parse`, hvidliste, r*()-kald som fordelinger), til Simulerings tilstanden "R code: which integral?" (`solve_mc_from_code`) |
| `R/motor_mc.R` | Multiple choice-tjek: scenarie-parser, fordelingsobjekter og motorerne (opremsning, analytisk, simulering). Påstandene og dommen ligger i `R/solvers_vaerktoej_mc.R`, udsagn om hændelser (`events: A, B, C`, eksakt min/max over atomerne) i `R/solvers_vaerktoej_mc_haendelser.R`, udsagn om Markovkæder (`markov:` med P, eller `markov: any finite chain` med modeksempeljagt og sætninger) i `R/solvers_vaerktoej_mc_markov.R` og visningen "Read as" under felterne (`mc_view_scenario`, `mc_view_claims`) i `R/solvers_vaerktoej_mc_visning.R` |
| `R/utils_input.R` | `parse_num`, `parse_vec`, `parse_int`, `parse_prob`, `parse_consts`, `make_fun`, `make_fun_vars`. Sikker evaluering med hvidliste (`SAFE_FUNS`) |
| `R/utils_format.R` | `fmt()` (tal som TeX), `fmt_txt()`, `frac_tex()`, `val_tex()` (brøk hvis muligt), `ptex()`, `tpl()`-skabeloner, `to_tex()` (R-udtryk → TeX), `cases_tex()`, `paren()`, `snap()` og `recognize_constant()` |
| `R/utils_numerik.R` | Numerisk integration med pæne fejl (`integ`, `integ_or_inf`) og hændelser i x som intervaller (`event_intervals`, `integ_intervals`) |
| `R/utils_dists.R` | Standardfordelingernes simulering og R-kald (`DIST_SAMPLERS`, `R_FUNS`), `dist_spec`, `dist_name_tex`, `Y_GIVEN_X` og momenterne E[Xᵏ] med bogstaver (`DIST_MOMENTS`, `dist_moment`). Selve fordelingstabellerne `DISC_DISTS` og `CONT_DISTS` ligger i `solvers_kap3_standard.R` og `solvers_kap4_standard.R` |
| `R/utils_result.R` | `new_result`, `answer`, `step`, rendering, `safe_solve`, `bind_result`, `result_area`, `sections_tag` (resultatet i afsnit) |
| `R/utils_afsnit.R` | Nummererede spørgsmål og afsnit (kun slået til på Markovkæder): `question_section` (regner ét spørgsmål, en fejl stopper kun det), `share_steps` ("See Q3, step 1."), `sections_result`, `q_name`. Slås til på en side med `fold = TRUE` i `question_rows_ui/_server`, `short`, `title` og `when` i typerne og `sections_result()` i solveren |
| `R/ui_helpers.R` | `calc_page`, `num_input`, `dist_param_inputs`, `opt_num`, `opt_vec`, `cond_js`, `dynamic_rows`, `question_rows_ui/_server`, `interval_row_ui`, `input_section`, `input_hint` |
| `R/book_refs.R` | Bogens engelske navne og afsnitsnumre (`BOOK_REFS`, `book_ref()`) og ugesedlernes sætninger (`SHEET_REFS`, `sheet_ref()`), brugt i mellemregningerne |
| `R/notes.R` | Indlæser `notes/*.md`, beskytter matematik mod markdown, søgning, `formula_panel(ids)` |
| `notes/*.md` | Noter. Hvert afsnit skrives `## Titel {#id}`. Matematik med `$...$` og `$$...$$` |
| `www/` | KaTeX lokalt (`www/katex/`), `app.css` og `app.js` (KaTeX-rendering, kopiér-knap, notefilter, menulinjens tilpasning til bredden) |
| `tests/testthat/` | `helper.R` indlæser `R/` og giver hjælperne `v()`, `ans()` og `q5()`. Én testfil pr. kapitel: `test-kap1-2.R`, `test-kap3.R`, `test-kap4.R`, `test-kap5.R`, `test-kap6-7.R`, `test-kap8.R`, `test-kap11.R`, `test-vaerktoejer.R`, `test-mc.R` og `test-grundlag.R` (input, formatering, noter). Sider bygget 14.11.2026 har hver sin fil (og `test-kap5-uafhaengige.R` for den uafhængige inputtype på Simultan tæthed): `test-kap4-afrunding.R`, `test-kap8-regression.R`, `test-kap8-kritisk.R`, `test-kap8-mle-tabel.R` og `test-kap8-estimator-taethed.R`. Siden Ugesedler har `test-ugesedler.R` (data, Venn-diagram, et par facit). Tilføjet 29.12.2026: `test-kap1-blanding-taethed.R`, `test-kap4-cdf-trin.R`, `test-kap4-stykkevis.R`, `test-kap4-cov.R` og `test-mc-tabelblok.R`, 30.12.2026: `test-kap4-eksp-cdf.R`, `test-kap5-summer.R`, `test-kap3-pmf-trin.R`, `test-kap5-uafh-tabel.R` og `test-mc-parameter-afledt.R`, `test-kap5-paper.R`, `test-mc-blokke.R`, `test-kap8-mle-paper.R`, `test-kap11-graense-paper.R` og `test-kap5-parameter.R`, 31.12.2026: `test-kap8-estimator-mean.R`, `test-kap8-regression-haeldning.R`, `test-kap11-langsigt.R` og `test-kap5-cdfz.R`, 1.1.2027: `test-vaerktoej-mc-kode.R`, `test-mc-haendelser.R`, `test-mc-betinget.R`, `test-mc-visning.R` og `test-mc-markov.R`, 2.1.2027: `test-kap11-pi-trin.R`, `test-kap34-ev-kode.R`, `test-vaerktoej-sim-eksakt.R`, `test-kap5-jpmf-spoergsmaal.R`, `test-find-parameter.R`, `test-kap8-estimator-kode.R`, `test-kap11-vaerdi.R` `test-kap11-afsnit.R` og `test-kap5-cov-bogstaver.R`. 3130 forventninger (2.1.2027) mod kendte værdier fra [IPSR], ugesedlerne og de gamle eksamenssæt |
| `docs/` | Detaljer, der ikke skal læses i hver session: `sider.md` (hvad hver side dækker, med funktionsnavne og beslutninger), `eksamensopgaver.md` (gamle opgaver fordelt på emner), `historik.md` (løste design- og forbedringspunkter) og `PLAN_multiple_choice.md` |
| `tools/` | Udviklingsværktøjer, som ikke er en del af appen. Chrome-stien og profilmappen står ét sted, `tools/chrome.mjs` (Mac og Windows, kan sættes med `CHROME`). Med appen kørende på port 8765: `node tools/tjek_sider.mjs ud.json` besøger alle sider i Chrome og melder fejl, `node tools/sammenlign_sider.mjs før.json efter.json` sammenligner to kørsler (tekst og synlige felter), `node tools/tjek_klik.mjs` prøver "+ Tilføj" og ×, og `node tools/skaermbillede.mjs <side-id> ud.png` tager et screenshot, og `node tools/tjek_eksamen.mjs [sæt] [opgave]` trykker "Udfyld siden for mig" for hver opgave på siden Eksamenssæt og melder, hvis målsiden viser en fejl (med `TJEK_ALT=1` skrives alle svar ud, så de kan sammenlignes med Kiderlens facitliste `Dokumenter/Gamle-eksamens-opgaver_2017-nuFACIT.pdf`) (kør den, når `R/eksamen_vejledning.R` eller en side ændres; `node tools/tjek_ugesedler.mjs [uge] [opgaver]` gør det samme for siden Ugesedler og skriver svarene ud; hænger den, så sæt `TJEK_PORT` til en anden port, fordi en gammel Chrome kan optage 9339). `Rscript tools/ombryd_linjer.R 120 <fil>` ombryder lange linjer og tjekker, at udtrykstræet er uændret |
| `.lintr` | Indstillinger til lintr, så VS Code kun viser reelle advarsler. `lintr::lint_dir("R")` skal give 0 fund |

**Før en ændring i `mod_*.R` committes:** kør `tools/tjek_sider.mjs` før og efter, og sammenlign med `tools/sammenlign_sider.mjs`. Modulerne har ingen andre automatiske tests.

### Resultat-kontrakten

Alle solvers returnerer:

```r
new_result(
  answers = list(answer("P(X \\le 3)", 0.65), ...),  # label i TeX, tal
  steps   = list(step("Forklaring i tekst", "TeX-formel"), ...), # step(..., table = df, fold = TRUE): tabel i trinnet; step(NULL, paper = list(intro, lines)): boksen "Write this on paper"
  code    = c("pbinom(3, 10, 0.3)"),                   # R-kode
  table   = data.frame(...),                           # valgfri
  plot    = function() { ... },                        # valgfri, base-R-grafik
  notes   = list("Faldgrube: ...")                     # valgfri; list(summary, text) er sammenklappelig
)
```

I et modul: `res <- reactive(safe_solve(...)) |> debounce(300)` og derefter `bind_result(output, res)`. UI'et laves med `calc_page(ns, inputs, note_ids = c(...))`.

### Konventioner og faldgruber

- **`tpl()`**: pladsholdere skrives med backticks, fx `tpl("P(X = `x`) = `v`", x = 3, v = 0.2)`. Tal formateres automatisk.
- **R's delvise matchning med `$`**: `P$m` matcher `P$mu`, hvis `m` ikke findes. Brug `P[["m"]]` til tjek af valgfrie felter. Det gav en fejl én gang.
- **Parametrisering følger bogen**, og oversættelsen til R sker i solveren:
  - Geometric(p) tæller forsøg: `dgeom(x - 1, p)`
  - Pascal(m, p) tæller forsøg: `dnbinom(x - m, m, p)`
  - N(μ, σ²) bruger **varians**: `pnorm(x, mu, sqrt(sigma2))`
  - Exponential og Gamma bruger rate λ
- **Matematik i tekst skrives altid med KaTeX**: i trinnenes tekst, noter, plotforklaringer og sidernes intro bruges `\(…\)` (fx `"Brug \(P(A \mid B) = P(A \cap B)/P(B)\)"`), aldrig `x^2`, `>=`, `exp(-2 * x)` eller `P(A ∩ B)` som almindelig tekst. Brugerens udtryk vises med `to_tex()`. Undtagelser: R-kode i noter om R, hjælpetekster der viser, hvad man skal taste (R-syntaks), feltnavne og valgmuligheder i menuer (kan ikke rendere KaTeX) samt tabelceller (Unicode). Gennemgået for hele projektet 9.10.2026.
- `to_tex()` skriver tal foran et udtryk uden prik (2x, −½ln(x)) og minus foran brøken (−rac{1}{2}).
- Inputfelter er tekstfelter, så brøker og udtryk virker. Komma accepteres som decimaltegn i enkelttal. I lister kan `;` bruges som skilletegn.
- Brugerudtryk (fx f(x)) må kun bruge funktioner i `SAFE_FUNS`. Nye funktioner tilføjes dér, og gerne også i `to_tex()`. Felterne regnes i `SAFE_ENV`, hvor `qt`, `pt` og `dt` er bundet til `stats` (registrets `qt()` skygger ellers). `qchisq`/`pchisq` og `qt`/`pt` er tilladte. Komma er kun decimaltegn i et felt uden parenteser, så `qchisq(0.975, 35)` og `choose(5,2)` virker. Tegn fra PDF (−, ×, ·, ≤, ≥, ≠, ², ³, ∼) oversættes af `norm_math()` (`MATH_CHARS`) og rettes i selve feltet af `app.js` (samme liste, capture-fase, så Shiny får den rettede værdi).
- **Al tekst i værktøjet er på engelsk** (Kenan, 16.11.2026), i sætningsbogstaver (sentence case). Fagtermer følger ugesedlerne og ellers [IPSR] (PDF, joint PDF, marginal PMF, expected value, unbiased, MSE …). Disse står stadig på dansk, fordi de er navne på kursets dokumenter: "Ugeseddel 3", ugesedlernes egne navne (Sætning A, Theorem 4.1′, Øvelse A, Afleveringsopgave, Del 1, Ugens udfordring) og eksamenssættenes navne ("Vinter 2024/25, Opgave 1"). Selve opgaveteksterne på Ugesedler og billederne på Eksamenssæt oversættes ikke. Kodekommentarer og CLAUDE.md er stadig på dansk. Oversat 16.11.2026 i fire dele: (a) menuer, startside og felter, (b) mellemregninger og fejlbeskeder, (c) noterne, (d) vejledningerne til Eksamenssæt og Ugesedler (titler, tips, facit, begrænsninger og de udfyldte værdier som Bayes-navne). Ugesedlernes egne bemærkninger (`fra_seddel`) og opgavernes navne ("1.5 Øvelse 13") står på dansk. Multiple choice-tjekket forstår både engelske og danske nøgleord (`independent:`/`uafhængige:`, `or`/`eller`, `table(`/`tabel(` …), men vejledningerne og hjælpen bruger de engelske. Interne id'er i valglister ("liste", "egen", "fordelinger", "sand"/"falsk") er stadig danske og må ikke oversættes.
- Design: kvadreret papir med rød margenlinje, blæk-blå formler og dobbeltunderstreget svar. Kun systemfonte. Se afsnittet "Visuelt design og brugervenlighed".
- **R-koden i resultatet har én sætning pr. linje** (Kenan, 16.11.2026). `code_tag()` deler selv linjer ved `;` med `tidy_code()` i `R/utils_result.R`: en kommentar til hele linjen kommer på sin egen linje over sætningerne, og en krop `{ a; b }` på én linje skrives ud med indrykning. Skriv alligevel helst én sætning pr. element i `code`.
- **Linjelængde**: kode ombrydes ved ca. 120 tegn, efter et komma og med fortsættelsen flugtende under første argument. Lange tekststrenge (trinnenes tekst, sidernes intro) må gå over.
- **Betingede felter** skrives med `cond_js(ns, id, værdier)` (og `negate = TRUE`), ikke med håndskrevet JavaScript. Rækker, der kan tilføjes og fjernes, bruger `dynamic_rows()`.
- **Nye svar tilføjes sidst i listen**, fordi tests finder svar ud fra placering (`v(r, i)`) eller label (`ans(r, "…")`). `answer()` har også `exact_tex` og `rel`.
- **Én definition pr. navn, og ingen død kode.** Fælles hjælpere ligger i `utils_*.R` eller `motor_*.R`, ikke i en kapitel-fil. Søg efter en hjælper, før du skriver en ny (`val_tex`, `ptex`, `paren`, `snap`, `recognize_constant`, `integ`, `is_fn` …). Fjern en funktion, når den sidste brug forsvinder. Hjælpere, der kun bruges af tests, ligger i `tests/testthat/helper.R`.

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
- **Menulinjen** står på én række. Den er delt i tre grupper med en tynd streg: Start og Pensum opgaver | kapitlerne | Værktøjer og Noter, og der er 12 px mellem menupunkterne. Appens navn vises først fra 1600 px (Kenan, 15.11.2026). Er skærmen smallere, tilpasser `www/app.js` menuen i trin, indtil den passer (klasserne `nav-fit-1` … `nav-fit-4` på body): 1 mindre luft (8 px), 2 "Pensum opgaver" → "Opgaver", 3 forkortede kapitelnavne ("1 Sands."), 4 kun numre. Det fulde navn står som tooltip. Målt 16.11.2026: 1280 px og bredere trin 0, 1229 trin 1, 993–1152 trin 3, under 992 hamburger-menu.
- **Øvetilstanden er fjernet** (Kenan, 2.1.2027): kontakten "Practice mode", knappen "Show next step" og koden bag dem i `www/app.js` og `app.css`. Alle trin og svar vises altid. Siden Eksamenssæt viser stadig opgaverne én ad gangen.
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

### Kendte designproblemer

De punkter, der blev løst 29.9.2026 og 2.10.2026, står i `docs/historik.md`. Stadig åbent:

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
| 8 Inferens → Simpel lineær regression, Test med kritisk værdi og styrke. 11 Markov → Markovkæder. Tilføjelser til Transformation (⌈X⌉) og Estimatorer og MLE (egen tæthed, PMF som tabel) | Bygget af Claude 14.11.2026 under gennemgangen af de gamle eksamenssæt (se `docs/eksamen_gennemgang.md`). Kenan har endnu ikke gennemgået dem |
| 11 Markov → Markovkæder | ✓ Gennemgået med Kenan 26.11.2026 ud fra 11.5 Øvelse 13: spørgsmålenes svar først, startfordeling til et senere tidspunkt og med ? (`X1: 1/2, 1/4, ?`), vejens sandsynlighed med formel, indsatte tal og resultat (Sætning E), R-kode til hvert spørgsmål, brøker vist som tastet, pile fra diagrammet med et trin, der forklarer matricen, bøjede pile i diagrammet. Se `docs/sider.md` |
| 3 Diskrete (3 sider) | ✓ Gennemgået med Kenan 2.10.2026: tabel som standard, spørgsmål som rækker ("+ Tilføj spørgsmål", komponent `question_rows_ui/_server` i `R/ui_helpers.R`), intet hovedsvar, svarnavne med funktionen (E[X²]), begrundelse for modellen, [IPSR]-henvisninger, interval med < eller ≤, Cov(U, V) |
| 4 Kontinuerte (3 sider) | ✓ Gennemgået med Kenan 2.10.2026: formler tjekket mod bogen, variansens definition E[(X − μ)²] i noter og trin, σ = √σ² ved standardisering, modelbegrundelse (`CONT_MODEL_WHY`), [IPSR]-henvisninger, interval med < eller ≤ (`interval_row_ui`), spørgsmål som rækker på Egen tæthed, X som standardfordeling på Transformation (`cont_density_expr`), f_Y(y) først |
| Værktøjer (Simulering, Hurtige opslag), Start, Noter | ✓ Gennemgået med Kenan 2.10.2026: simulering i to trin (`solve_mc_two_stage`, Vinter 2024/25), R-koden åben under svaret (`res$code_first`), sætning om store tals lov (`lln_step`), N = 1 000 000 som standard (som Kiderlen, Kenan 24.11.2026; før 100 000), eksamensformuleringer i søgningen, kapitel med én side har titlen som link, integration og simulering flyttet til `notes/09-vaerktoejer.md`, kun den aktive side understreget i menuen |

### Bogen og henvisninger

- **De gamle eksamenssæt ligger også opdelt i `EksamensætOpdelt/`** (18 PDF'er, én pr. sæt, fx `Vinter_2023_2024.pdf`, `Sommer_2026_reeksamen.pdf`), kun lokalt. Siden Eksamenssæt bruger dem kun til linket "Open the whole set as PDF", som skjules, når PDF'en mangler (fx hos medstuderende, der henter fra GitHub). Sættenes liste og billederne kommer fra `www/opgaver/opgaver.csv`. Vinter 2025/26 har ingen facit fra Kiderlen. Vejledningen (31.12.2026) har svar, der er regnet med værktøjet og tjekket i hånden.
- **Bogen ligger i mappen `Dokumenter/`** som `[IPSR] Probability, Statistics and Random Processes.pdf`, sammen med `Gamle-eksamens-opgaver_2017_til_nu-Ny.pdf`, Kiderlens facitliste `Gamle-eksamens-opgaver_2017-nuFACIT.pdf` (kun svar, 17 sæt uden Vinter 2025/26) og `Ugesedler01-14.pdf`, kun lokalt (`*.pdf` står i `.gitignore`, så de kommer ikke på GitHub). PDF-teksten kan være forvansket i formler (fx blev 2θ⁻²x til "2θ−2x"), så tjek en opgaves formel på selve siden, før den bliver til en test. Lokalt kan teksten trækkes ud og søges i (på Mac er `pdftotext` ikke installeret; brug Python med `pypdf` i et venv i scratchpad, eller læs siderne som billeder), fx efter "Theorem 4.1" eller "Example 4.9". Ugesedlernes PDF giver kun lidt tekst ud, så søg også i `R/ugeseddel_vejledning.R`. I cloud-miljøet er probabilitycourse.com blokeret.
- **Bogens ord bruges i teksten**: "range" \(R_X = \{x \mid f_X(x) > 0\}\) ([IPSR] 4.1.1), ikke "støtte". "Continuous random variable with PDF …", "random variable with the following PMF".
- Bogen kaldes **[IPSR]** i al tekst, Kenan ser.
- **Pensum står i afsnittet "Kursets pensum" øverst** (Kiderlens endelige liste af 27.11.2026, indført 28.12.2026).
- Henvisningerne bruger bogens afsnitsnumre og engelske navne, fx "[IPSR] 1.4.2 Law of total probability" og "[IPSR] 2.1.3 Unordered sampling without replacement: combinations". Numrene følger bogens afsnitsinddeling som i onlineudgaven (1.2 Review of set theory, 1.3 Random experiments and probabilities, 1.4 Conditional probability, 2.1 Counting, 3.1 Basic concepts, 3.2 More about discrete random variables, 4.1 Continuous random variables, 4.2 Special distributions). Definitionsnumre (fx "Definition 3.2") bruges ikke, fordi Claude ikke kan se dem.
- De står samlet i `R/book_refs.R` (`name` + `nr`, bruges af `book_ref()` i mellemregningerne for kapitel 1 og 2) og som "*[IPSR] …*"-linjen øverst i hvert noteafsnit i `notes/*.md`. Noteafsnit, der ikke er fra bogen (Kiderlens integrationsregler, simulering), har ingen [IPSR]-linje.
- Afviger Kenans udgave, rettes numrene i `R/book_refs.R` og i noternes "*[IPSR] …*"-linjer.
- Kenan nævnte selv "eksempel 1.10" (konsekvenser af aksiomerne), så den henvisning er fra bogen og står som "[IPSR] eksempel 1.10".

### Udviklingsmiljø i skyen (til Claude)

Gælder kun en cloud-container. Lokalt på Kenans Mac er R installeret, og screenshots og sidetjek laves med `tools/*.mjs` og Chrome (se `tools/` i arkitekturtabellen). R er ikke installeret i cloud-containeren fra start. Sådan kan appen køres og ses:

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

## Status: sider og filer

Kapitel 1–5, dele af 6–8 og værktøjerne er bygget. `docs/sider.md` beskriver, hvad hver side dækker: opgavetyper, funktionsnavne, tests og beslutningerne fra gennemgangen med Kenan. **Læs afsnittet om siden dér, før du ændrer den, og opdatér det bagefter.**

| Menu | Side (id i registret) | Solver | Modul |
|---|---|---|---|
| Start | Start (`guide`) | | `mod_start.R` |
| Pensum opgaver | Eksamenssæt (`eksamen`, ikke i registret) | `eksamen_vejledning.R` (data) | `mod_eksamen.R` |
| | Ugesedler (`ugesedler`, ikke i registret) | `ugeseddel_vejledning.R` (data) | `mod_ugesedler.R` |
| 1 Sandsynlighed | To hændelser (`two`), Tre hændelser (`three`), Total sandsynlighed og Bayes (`bayes`) | `solvers_kap1_haendelser.R` | `mod_kap1_2.R` |
| | Endeligt udfaldsrum (`space`) | `solvers_kap1_udfaldsrum.R` | `mod_kap1_2.R` |
| | Total sandsynlighed og Bayes med fordelinger (`mix`) | `solvers_kap1_blanding.R` | `mod_kap1_2.R` |
| 2 Kombinatorik | Kombinatorik (`komb`) | `solvers_kap2_kombinatorik.R` | `mod_kap1_2.R` |
| 3 Diskrete | Standardfordelinger (`disc`) | `solvers_kap3_standard.R` | `mod_kap3_4.R` |
| | Diskret variabel med given PMF (`cdisc`) | `solvers_kap3_egen_pmf.R` | `mod_kap3_4.R` |
| | To uafhængige variable (`twoindep`) | `solvers_kap3_to_uafhaengige.R` | `mod_kap3_4.R` |
| 4 Kontinuerte | Standardfordelinger (`cont`) | `solvers_kap4_standard.R` | `mod_kap3_4.R` |
| | Kontinuert variabel med given PDF (`ccont`) | `solvers_kap4_egen_pdf.R` | `mod_kap3_4.R` |
| | Transformation Y = g(X) (`trans`) | `solvers_kap4_transformation.R`, `solvers_kap4_afrunding.R` (⌈X⌉, ⌊X⌋ og P(A \| B)) | `mod_kap3_4.R` |
| 5 To variable | Simultan PMF (`jpmf`, "Joint PMF (table or formula)") | `solvers_kap5_simultan_pmf.R`, `solvers_kap5_simultan_pmf_spm.R` (spørgsmålene P(A), standardfordeling, betinget PMF for alle x, uafhængighed) | `mod_kap5.R` |
| | Simultan tæthed (`jpdf`) | `solvers_kap5_simultan_pdf.R`, `solvers_kap5_uafhaengige.R` (X og Y uafhængige og givet hver for sig) | `mod_kap5.R` |
| | Fordelingen af Z = g(X, Y) med CDF-metoden (`cdfz`) | `solvers_kap5_cdf_metode.R` | `mod_kap5.R` |
| | Kovarians og varians af summer (`cov`), Betinget forventning og total varians (`totvar`) | `solvers_kap5_kovarians.R`, `solvers_kap5_kovarians_bogstaver.R` (bogstaver som parametre) | `mod_kap5.R` |
| 6 Flere variable | Min, maks og summer (`minmax`) | `solvers_kap6_minmax_summer.R` | `mod_kap6_8.R` |
| 7 Grænser | Normalapproksimation (`clt`) | `solvers_kap7_clt.R` | `mod_kap6_8.R` |
| 8 Inferens | Konfidensinterval og test (`ttest`) | `solvers_kap8_test_ki.R` | `mod_kap6_8.R` |
| | Pivot og konfidensinterval for θ (`pivot`) | `solvers_kap8_pivot.R` | `mod_kap6_8.R` |
| | Estimatorer og MLE (`estim`) | `solvers_kap8_estimator.R`, `solvers_kap8_estimator_kode.R` (læsning af x1 + ... + xn og R-koden), `solvers_kap8_estimator_taethed.R` (også mean(g(x)) med LOTUS), `solvers_kap8_mle.R`, `solvers_kap8_mle_tabel.R` | `mod_kap6_8.R` |
| | Simpel lineær regression (`regr`) | `solvers_kap8_regression.R` | `mod_kap6_8.R` |
| | Test med kritisk værdi og styrke (`crit`) | `solvers_kap8_kritisk.R` | `mod_kap6_8.R` |
| 11 Markov | Markovkæder (`markov`) | `solvers_kap11_markov.R` (kæden og About the chain), `solvers_kap11_spoergsmaal.R` (én funktion `markov_q_<type>` pr. spørgsmål), `solvers_kap11_vaerdi.R` (forventet værdi, hvor kæden ender, sikker absorption, langsigtet gennemsnit) | `mod_kap11.R` |
| Værktøjer | Simulering (`sim`) | `solvers_vaerktoej_simulering.R` | `mod_vaerktoej_simulering.R` |
| | Lommeregner (`cas`) | `solvers_vaerktoej_cas.R` | `mod_vaerktoej_cas.R` |
| | Integraler (`integ`) | `solvers_vaerktoej_integraler.R` | `mod_vaerktoej_integraler.R` |
| | Tegn mængde (`draw`) | `solvers_vaerktoej_tegn.R` | `mod_vaerktoej_integraler.R` |
| | Multiple choice-tjek (`mc`) | `solvers_vaerktoej_mc.R`, `solvers_vaerktoej_mc_haendelser.R`, `solvers_vaerktoej_mc_markov.R`, `solvers_vaerktoej_mc_visning.R`, `motor_mc.R` | `mod_vaerktoej_mc.R` |
| | Hurtige opslag (`quick`) | `solvers_vaerktoej_opslag.R` | `mod_vaerktoej_opslag.R` |
| Noter | Noter (`notes`) | `notes.R` | `mod_noter.R` |

## Mangler

Prioriteringen bygger på en gennemgang af de gamle eksamenssæt fra vinter 2017/18 til sommer 2026 (18 sæt). Hyppigheden angiver, hvor ofte opgavetypen forekommer.

### A. Forbedringer til kapitel 1–4

Punkt A1–A14 er alle lavet. Listen med eksamenseksempler står i `docs/historik.md`.

### B. Nye kapitler

Hyppighed er ud fra de gamle eksamenssæt. ✓ = lavet (kapitel 5: 23.10.2026, kapitel 6–8: 3.11.2026, Markovkæder, regression, kritisk værdi og ⌈X⌉: 14.11.2026).

| Prioritet | Emne | Hyppighed | Opgavetyper, der skal dækkes |
|---|---|---|---|
| 1 ✓ | **Kap. 5 – To diskrete variable (simultan PMF-tabel)** | Hvert sæt | Indtast tabel → marginaler, P(hændelse), betinget PMF P_{X\|Y}, uafhængighed, E[g(X, Y)], Cov, korrelation, fordelingen af Z = g(X, Y) som ny tabel (fx Z = \|X\|, Z = \|X\| + Y, Z = Y/X), udfyld manglende celler ud fra marginaler |
| 2 ✓ (modeksempeljagt i Multiple choice-tjek 1.1.2027; symbolsk p lavet 28.12.2026) | **Markovkæder (11.2)** | Hvert sæt, ofte 2–3 spørgsmål | Matrix eller diagram → n-trins-sandsynligheder (Pⁿ) med og uden startfordeling, klasser, rekurrent/transient, periode, irreducibel, stationær fordeling og entydighed, grænsefordeling, absorptionssandsynligheder, forventet tid til absorption, middelventetid/mean return time (1/πᵢ), P(X₀ \| X₂) via Bayes, kæden Yₙ = X₂ₙ (P²) |
| 3 ✓ | **Kap. 5 – To kontinuerte variable** | Næsten hvert sæt | Simultan tæthed på et område (fx 0 < y < x < 1) → marginaler, uafhængighed, E[XY], P(område) som dobbeltintegral med skitse af integrationsområdet, betinget tæthed |
| 4 ✓ | **Kovarians-regneregler** | Ofte | Cov(aX + bY, cX + dY + e) ud fra Var og Cov, Cov(X + Y, X − Y), Cov(V, W) med kvadrater |
| 5 ✓ | **Kap. 8 – t-test og konfidensintervaller** | Hvert sæt | Data eller (x̄, s², n) → t-test (to- og ensidet), p-værdi, konfidensinterval, forklaring af signifikansniveau og konfidensinterval i ord. z-test for andele og store stikprøver |
| 6 ✓ | **Kap. 8 – Estimatorer** | Hvert sæt | Bias, varians, MSE for lineære estimatorer, sammenligning af to estimatorer, MLE (diskret PMF med θ og data, kontinuert tæthed), log-likelihood |
| 7 ✓ | **Kap. 8 – Simpel lineær regression** | Næsten hvert sæt | Data → β̂₀, β̂₁, forudsigelse ved given x, MSE(β̂₁) = σ²/Sxx, R² (coefficient of determination), `lm()`-output |
| 8 ✓ | **Kap. 8 – Test med én observation og kritisk værdi** | Ofte | Find c så α = 0.05, styrke, for Exp, χ², egne tætheder og N |
| 9 ✓ | **Betinget forventning og varians** | Nogle gange | X \| Y ~ N(y, 1) → Var(X) via lov om total varians, E[Z] for Z \| X ~ Uniform(0, x) |
| 10 ✓ | **Min/maks og ⌈X⌉** | Nogle gange | Min af eksponentielle, maks af to eksponentielle, min af geometriske |
| 11 ✓ | **Multiple choice-tjek** (se `docs/PLAN_multiple_choice.md`, lavet 3.11.2026; Markovkæde-udsagn med modeksempeljagt lavet 1.1.2027, modeksempeljagt for "gælder altid" uden Markovkæder mangler) | Ofte (8 point pr. opgave) | Noter med typiske udsagn og fælder: χ²- og t-fordeling ud fra normalfordelte, lineære kombinationer af normalfordelte, Poisson-summer, P(A ∪ B) ≠ P(A)P(B) osv. |
| 12 | **χ², t og F** som kontinuerte fordelinger | Følger af 5–8 | Fraktiler og halesandsynligheder, R-oversættelse |
| 13 ✓ | **Kap. 6 – Summer og tilfældige summer** | Nogle gange | Summer af uafhængige Poisson, Binomial, Gamma og Normal (Sætning B) med genkendt fordeling. Tilfældige summer V = Σ_{i=0}^{X} Yᵢ: E[V] = E[antal led]·E[Y] (Vinter 2020/21 Opg 10, compound Poisson på Ugeseddel 8) |
| 14 ✗ | **Kap. 6 – Moment-genererende funktion** | Bygges ikke | 6.1.3 er ikke pensum (endelig liste 27.11.2026). Den eneste opgave, Ugeseddel 6 Øvelse B, står med facit på siden Ugesedler |
| 15 ✓ | **Kap. 7 – Normalapproksimation (CLT)** | Ofte | Poisson(500) mellem 490 og 510 (22/23), mindst 3050 uheld med Poisson(3000) (20/21), 180 eller færre med Poisson(200) (2022), n så X̄ er højst 0.4 fra μ med 95 % sikkerhed (2018). Vis eksakt værdi og normalapproksimation side om side, med og uden kontinuitetskorrektion |
| 16 | **Kap. 7 – Store tals lov og konvergens som tekst** | Ofte, ofte i multiple choice | Sætning om store tals lov (findes som `lln_step`), konvergens i sandsynlighed og fordeling, konsistens af en estimator (Ugeseddel 10, udfordringen om λ̂ = (n − 1)/(n X̄)) |

### Gamle eksamensopgaver fordelt på emner (til tests)

Tabellen står i `docs/eksamensopgaver.md`. Når en ny beregner bygges, lægges mindst to af opgaverne derfra ind i `tests/testthat/` med facit.

### C. Tekniske forbedringer

- Transformation uden invers bruger et gitter på [-50, 50] ved uendelig støtte, og f_Y findes ved numerisk differentiation. Det er langsomt og kun omtrentligt. Ikke-monotone g (Y = X², Y = \|X\|) bør deles op i monotone stykker symbolsk.
- `renv` bør låse pakkeversionerne inden eksamen.
- Mørk tilstand mangler (kan spare batteri på OLED-skærme).

Kodekvalitet, der står tilbage efter oprydningen 13.11.2026 (se `docs/historik.md`):

- Fire funktioner er meget lange (målt 27.12.2026): `solve_joint_pdf` (ca. 360 linjer), `solve_transform` (ca. 300), `solve_custom_cont` (ca. 230) og `joint_questions` (ca. 210). De bør deles i én funktion pr. spørgsmålstype, næste gang siden alligevel ændres. Testene dækker dem, så det kan gøres trygt.
- Der er to symbolske systemer: polynomier som koefficientvektorer i `motor_integration.R` og monomier i `motor_symbolsk.R`. De overlapper lidt (fx `has_x` og `has_var`), men bruges til forskellige ting.
- Ca. 1500 linjer er over 120 tegn (27.12.2026), heraf ca. 440 i vejledningsdataene (`ugeseddel_vejledning.R`, `eksamen_vejledning.R`). Det er mest lange tekster og TeX-strenge i `step()`, som ikke kan ombrydes uden at dele strengen, og linjer med flere sætninger adskilt af `;`.
- Modulerne (`mod_*.R`) har ingen automatiske tests. De tjekkes i browseren.

## Arbejdsstil (til Claude Code)

- Arbejd direkte på `main` og push dertil. Fra Claudes shell på Macen fejler `git push` (intet GitHub-login), så commit, og bed Kenan pushe selv. Der skal ikke laves feature-grene eller pull requests, medmindre Kenan beder om det.
- Kenan foretrækker **guidet opdagelse** frem for færdige løsninger, når målet er at lære. Spørg, om han selv vil prøve et trin, før du skriver det hele. Når han beder om en ændring af værktøjet, så lav den, og forklar bagefter.
- Han svarer hellere i fritekst end i spørgeskemaer med knapper. Stil spørgsmål som en nummereret liste i almindelig tekst.
- Han arbejder på sin egen computer med `git pull` på `main` og genstarter selv appen. Mind ham om at genstarte og opdatere browseren (Ctrl+F5), når `app.R` eller `R/` er ændret.
- Han kan lide **forklaringer i almindeligt sprog med konkrete eksempler og tabeller** frem for tæt symbolsk notation.
- Skriv tests med bogens løste opgaver som facit **før** eller sammen med ny solver-kode.
- Hold solvers fri for Shiny-afhængigheder, så de kan testes direkte.
- Tjek at intet nyt kræver internet.
- Følg afsnittet "Visuelt design og brugervenlighed" ved alle UI-ændringer, og gennemgå tjeklisten før commit.
- Brug de gamle eksamenssæt som testcases: læg opgavens facit ind i `tests/testthat/`, når en ny beregner bygges.

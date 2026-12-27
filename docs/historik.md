# Historik: løste punkter

Flyttet fra CLAUDE.md 13.11.2026. Alt her er lavet. Det er gemt, fordi begrundelserne kan være nyttige,
hvis et punkt skal ændres igen.

## Designproblemer, der er løst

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

## Forbedringer til kapitel 1–4 (A1–A14, alle lavet)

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

## Oprydning 13.11.2026

- Død kode fjernet (9 funktioner og konstanter, 15 lokale variable). Dubletter samlet: `ntex` = `val_tex`,
  `is_call` = `is_fn`, to ens `opt_vec`, to ens stykker kode til Y givet X, to ens stykker til rækker med + og ×.
- Filerne i `R/` omdøbt efter kapitel (`solvers_kapN_*`, `solvers_vaerktoej_*`, `motor_*`), `mod_nye.R` delt ud,
  `solvers_kap8.R` delt i test_ki, estimator og mle, transformation skilt fra egen PDF, multiple choice delt i
  motor og solver. Fælles hjælpere samlet i `utils_format.R`, `utils_input.R`, `utils_numerik.R` og
  `motor_polynomier.R`.
- `test-solvers.R` (1130 linjer) delt i én fil pr. kapitel med fælles `helper.R`. Samme 649 forventninger.
- 509 lange linjer ombrudt efter komma; udtrykstræet er uændret. `.lintr` tilføjet (0 fund i `R/`).
- CLAUDE.md slanket: detaljer om siderne, eksamensopgaverne og denne historik ligger nu i `docs/`.

## Tjek mod Kiderlens facitliste 21.12.2026

Facitlisten (`Dokumenter/Gamle-eksamens-opgaver_2017-nuFACIT.pdf`, 17 sæt, uden Vinter 2025/26) blev sammenlignet
med svarene fra "Udfyld siden for mig" (`TJEK_ALT=1 node tools/tjek_eksamen.mjs` skriver alle svar ud). Af 272
delspørgsmål gav 240 facit direkte, 10 efter rettelserne nedenfor, 18 delvist (multiple choice med åbne udsagn,
svar med bogstaver regnet med eksempeltal, svar der skal sættes sammen i hånden) og 4 var ikke dækket. Ingen
beregning var forkert; fejlene lå i vejledningens input:

- Vinter 2017/18 Opg 1 og Sommer 2018 Opg 1: P_Y er 0.3, 0.4, 0.3 (ikke 0.4, 0.3, 0.3). Cov = −3.46, P(Y > −1) = 0.7.
- Vinter 2019/20 Opg 2: CDF'en er x³ (ikke x^(1/3)). E[X] = 3/4.
- Vinter 2021/22 Opg 5: P(0) = 3θ(1 − θ)², P(1) = (1 − θ)³. θ̂ = 5/9.
- Sommer 2022 Opg 11: V = (X − Y)², W = (X + Y)². Cov = 0.
- Sommer 2023 Opg 6: H₁: θ > 1422 er ensidet. p = 0.1133, H₀ forkastes.
- Vinter 2020/21 Opg 2: `exFill` i `www/app.js` skrev λ = 100 i det gamle felt `par_lambda` fra Exponential, før
  Shiny tegnede Poisson-felterne om. Den venter nu, til felterne efter en valgliste er tegnet om.

Testene for Vinter 2017/18 og Vinter 2021/22 havde de samme fejl og er rettet til facit.

## Mac og oprydning i værktøjerne 21.12.2026

- Kenan bruger kun Mac fremover. `start_mac.command` starter appen ved dobbeltklik; `start_windows.bat` beholdes
  til medstuderende på Windows.
- Billederne af eksamensopgaverne (`www/opgaver/`, 170 PNG og `opgaver.csv`) er på GitHub. PDF'erne er det ikke
  (`*.pdf` i `.gitignore`), så linket "Open the whole set as PDF" kun vises lokalt.
- Scripts i `tools/` finder Chrome via `tools/chrome.mjs` (Mac, Windows eller `CHROME`), og profilmapperne ligger
  i `os.tmpdir()`.
- Værktøjet til at klippe opgaverne ud af PDF'erne (`tools/klip_opgaver.py`, `pdf_tekst.py`, `pdf_sider.mjs`) er
  fjernet, fordi der ikke kommer flere sæt. Sidste version ligger i commit `a37429a`.
- Ingen nye eksamenssæt eller ændringer i materialet før eksamen.

## Gennemgang af docs 27.12.2026

- CLAUDE.md, README.md og `docs/` opdateret til projektets tilstand: 1233 forventninger i testene, filnavnene i
  `Dokumenter/`, PDF-søgning på Mac, Windows-starteren (finder selv R), og de løste tekniske punkter fjernet fra
  listen (heltals-ticks på PMF-plottet, `start_windows.bat` i repoet).


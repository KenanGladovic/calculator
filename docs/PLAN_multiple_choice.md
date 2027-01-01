# Arbejdsplan: multiple choice-tjekker

Til Claude Code. Læs `CLAUDE.md` først. Alle regler dér gælder også her: ren base R (ingen nye pakker), offline, ingen sprogmodeller, solvers uden Shiny, `new_result()`-kontrakten, tests før kode, designprincipperne og tjeklisten før commit.

Planen erstatter punkt B11 "Multiple choice-hjælper" i `CLAUDE.md`.

**Status (27.12.2026):** planen er gennemført 3.11.2026 og gemt som baggrund for beslutningerne. Udsagn om Markovkæder kom til 1.1.2027 (`R/solvers_vaerktoej_mc_markov.R`): en given kæde regnes eksakt, og for "alle endelige kæder" ledes efter modeksempler blandt K1–K8 og alle 353 grafstrukturer med højst 3 tilstande, med en liste af sætninger som eneste vej til "sikkert sand" (se noten `mc-markov`). Modeksempeljagt for "gælder altid" uden Markovkæder står stadig tilbage. Siden er beskrevet i `docs/sider.md`. Kiderlens facitliste (`Dokumenter/Gamle-eksamens-opgaver_2017-nuFACIT.pdf`) findes nu og kan bruges til at tjekke facit i afsnittet nedenfor.

## 1. Formål

Multiple choice-opgaverne ("List uden argumenter alle korrekte udsagn blandt de 10 nedenstående") er med i næsten alle eksamenssæt siden 2022 og giver 8–10 point. Værktøjet skal **tjekke** Kenans svar. Det skal ikke gætte på dansk tekst. Kenan oversætter selv hvert udsagn til et kort udtryk.

Arbejdsgangen på siden:

1. Kenan beskriver **scenariet** én gang (variable, fordelinger, uafhængighed, afledte variable).
2. Han skriver **udsagnene** som påstande, ét pr. række, med opgavens nummer.
3. Værktøjet vurderer hver påstand og giver en dom på tre niveauer med begrundelse.
4. Nederst står svaret i eksamensformat: "Sikkert sande: (3), (7), (9)".

**Ikke med i denne omgang:** modeksempeljagt (tilfældigt genererede Markovkæder/PMF'er til "gælder altid"-påstande). Den bygges, når kurset når Markovkæder. Arkitekturen skal dog gøre det let at tilføje den som en ny "motor" senere (se afsnit 4).

## 2. Eksempel på input (Vinter 2022/23, Opgave 6)

Scenarie:

```
X ~ N(2, 9)
Y ~ N(0, 1)
Z ~ N(0, 1)
uafhængige: X, Y, Z
```

Udsagn:

| Nr | Påstand |
|---|---|
| 1 | `E(X^2) == 4` |
| 2 | `P(Z <= -1.96) == 1 - P(Z >= 1.96)` |
| 3 | `fraktil(Z, 0.5) == 0` |
| 4 | `X/3 + Y ~ N(2/3, 4)` |
| 5 | `X - Y ~ N(2, 8)` |
| 6 | `X^2 ~ chisq(1)` |
| 7 | `((X - 2)/3)^2 + Y^2 ~ chisq(2)` |
| 8 | `cor(X, Z) > 0` |
| 9 | `Cov(Y + Z, Y - Z) == 0` |
| 10 | `cor(X + Y, X + Z) == 1` |

Forventet svar: (3), (7), (9). Dette er også sidens udfyldte eksempel.

## 3. Sproget (scenarie og påstande)

### 3.1 Scenarie, én linje pr. element

| Linje | Betydning |
|---|---|
| `X ~ N(2, 9)` | Standardfordeling med **[IPSR]'s parametrisering** (genbrug navnene og R-oversættelsen i `R/utils_dists.R`: Bernoulli, Binomial, Geometric, Pascal, Hypergeometric, Poisson, Uniform, Exponential, N, Gamma, plus `chisq(k)` og `t(k)`) |
| `X ~ pmf(c(-1, 0, 1), c(0.2, 0.3, 0.5))` | Egen diskret fordeling |
| `X ~ pdf(3*x^2, 0, 1)` / `X ~ cdf(x^3/8, 0, 2)` | Egen kontinuert fordeling på et interval. Simulering via invers CDF på et fint gitter (`approxfun`), ikke `uniroot` pr. udfald |
| `(X, Y) ~ tabel(x = c(0, 1, 2), y = c(-1, 0, 2), p = c(...))` | Simultan PMF, rækkevis. Genbrug parseren fra "Simultan PMF (tabel)" i kapitel 5, hvis det er muligt |
| `Z = X * abs(Y)` | Afledt variabel (et udtryk i tidligere variable) |
| `uafhængige: X, Y, Z` | **Uafhængighed skal skrives eksplicit.** Variable, der ikke er erklæret uafhængige (og ikke har en simultan tabel), må ikke kombineres. En påstand, der kræver deres fælles fordeling, får status "kan ikke tjekkes: den fælles fordeling af X og Z er ikke givet". Se Sommer 2026, Opg 3, hvor Z ikke er uafhængig af X |
| `parameter s > 0` / `parameter p i (0, 1)` / `parameter n heltal >= 1` | Ukendt parameter, se afsnit 6 |

### 3.2 Påstande

| Form | Eksempler |
|---|---|
| Sammenligning `==`, `!=`, `<`, `<=`, `>`, `>=` mellem to størrelser | `E(X^2) == 1`, `P(X > 0) > P(Z > 0)` |
| Fordelingspåstand `udtryk ~ Fordeling(...)` | `Y - X ~ Poisson(1)`, `Z ~ Uniform(0, 8)` |
| Prædikater | `uafh(X, Y)`, `samme(X, Y/2)` (samme fordeling), `kontinuert(Z)`, `diskret(W)` |
| Værdimængde | `R(Z) == {0, 1, 2, 4}` (diskret, kun værdier med positiv sandsynlighed, som [IPSR]'s range), `R(X) == (0, Inf)` (kontinuert) |

Størrelser: `E(g)`, `Var(g)`, `sd(g)`, `Cov(g, h)`, `cor(g, h)`, `P(hændelse)`, `P(A | B)`, `fraktil(g, q)`, `median(g)`, `mean_n(X, n)` (gennemsnit af n uafhængige kopier af X), tal og eksakte udtryk (`1/32`, `exp(-3)`, `1 - exp(1)/6`).

**Notation i hændelser.** Inde i `P()` betyder `|` på øverste niveau "givet" (som i matematik). "Eller" skrives `eller` (eller `||`), "og" skrives `og` (eller `&`). **Konflikt:** tabellen "Sådan skrives en betingelse" i kapitel 5 bruger `|` for "eller". Spørg Kenan, før notationen låses. Forslag: brug `eller` og `og` som ord begge steder.

**Faldgruber i parseren:**

- `min` og `max` skal oversættes til `pmin` og `pmax`, fordi alt evalueres vektoriseret over simuleringerne.
- `Cov(X, 3)` og `Var(5)` skal give 0 (konstanter).
- Parse med `parse()` og gå syntakstræet igennem. Kun funktioner i `SAFE_FUNS` (udvid listen) og de nye nøgleord er tilladt.
- Fejl vises på dansk på rækkens plads ("Tjek udsagn 4: ukendt variabel W"), aldrig som rå R-fejl.

## 4. Motorer: eksakt først, simulering bagefter

Hver påstand prøves først med en eksakt motor. Simulering bruges kun, når ingen eksakt motor kan klare den. Resultatet skal altid vise **grundlaget** ("eksakt: opremsning", "eksakt: momenter", "simulering, N = 1 000 000").

Begrundelse: en simulering kan aldrig vise, at to tal er præcis ens. Den kan heller ikke vise, at `cor(X, Z) > 0` er falsk, når den sande værdi er præcis 0. Eksakte motorer kan.

| Motor | Hvornår | Hvad den kan |
|---|---|---|
| **Opremsning** | Alle indgående variable er diskrete med endelig værdimængde eller en hale under 1e−12 (Poisson, Geometric osv. afskæres) | Den simultane PMF opstilles (produkt ved uafhængighed, ellers tabellen), og E, Var, Cov, cor, P, P(A \| B), R(), uafh() og fordelingspåstande (PMF sammenlignes celle for celle) beregnes eksakt |
| **Momenter** | Polynomier i uafhængige variable med kendte momenter | E, Var, Cov, cor via `mp_of`/`mp_expect` fra kovarians-siden |
| **Normal-lineær** | Lineære kombinationer af uafhængige normalfordelte | Fordelingen er N(Σaᵢμᵢ + b, Σaᵢ²σᵢ²) eksakt, og P() via `pnorm` |
| **Summer** | Summer af uafhængige Poisson, Binomial med samme p og Gamma med samme λ (Ugeseddel 8, Sætning B) | Fordelingspåstande eksakt, også `mean_n` for Poisson |
| **Én kontinuert variabel** | Udtrykket afhænger kun af én kontinuert variabel | E via `integrate()`, P via intervaller (`event_intervals`) |
| **Simulering** | Alt andet | Afsnit 5 |
| Modeksempeljagt (Markovkæder) | `markov: any finite chain` | Lavet 1.1.2027: bibliotek K1–K8 + alle strukturer med r ≤ 3, sætninger i `MKC_RULES`, ny dom "No counterexample found" (aldrig sikkert sand) |

Motorerne skal have samme grænseflade (fx `engine_try(claim, scenario)` returnerer `NULL` eller et resultat med `estimate`, `se = 0`, `basis`), så en ny motor kan sættes ind i listen uden at røre resten.

## 5. Simulering og dommen på tre niveauer

### 5.1 Simulering

- N = 1 000 000 udfald pr. grundvariabel, med fast seed (vises på siden og kan ændres). Simuleringerne caches pr. scenarie, så ti påstande deler dem.
- Afledte variable og udtryk evalueres vektoriseret.
- **Usikkerhed med batch-metoden** for alle størrelser: del de N udfald i 100 batches, beregn størrelsen i hver, og brug SE = sd(batch-estimater)/√100. Det virker ens for E, Var, Cov, cor, fraktiler og betingede sandsynligheder. For P(A \| B) bruges kun udfald med B i hver batch. Er B sjælden, så antallet bliver lille, gives "i tvivl" med forklaring.
- `mean_n(X, n)` med stort n: antallet af gentagelser skaleres ned, så det samlede antal træk højst er ca. 1e7. Det skal stå i mellemregningerne.
- Tidsbudget ca. 2 sekunder pr. scenarie på Kenans laptop (batteri). Mål det og skriv tallet i `CLAUDE.md`.

### 5.2 Tolerance δ ud fra hvordan påstanden er skrevet

- Står der et **decimaltal** med k decimaler (fx `0.251`), er tallet afrundet: δ = 0.5 · 10⁻ᵏ. Det matcher eksamensformuleringer som "afrundet til to gældende decimaler" (Sommer 2024, Opg 8).
- Er det et **eksakt udtryk** (heltal, brøk, `exp(-3)`), er δ = 0 i de eksakte motorer. I simuleringen bruges δ = 0.001 · max(1, |værdi|), så "sikkert sand" kun gives, når simuleringen er meget præcis.

### 5.3 Dommen (z = 4)

Lad d = venstre side − højre side og SE være usikkerheden på d (0 i eksakte motorer). Konfidensintervallet for d er [d − 4·SE, d + 4·SE].

| Påstand | Sikkert sand | Sikkert falsk | I tvivl |
|---|---|---|---|
| `a == b` | Hele intervallet ligger i [−δ, δ] | Hele intervallet ligger uden for [−δ, δ] | Ellers. Fx 0.250 mod 0.251, når usikkerheden er større end forskellen |
| `a < b`, `a <= b` (og omvendt) | Hele intervallet ligger på den rigtige side af 0 og uden for [−δ, δ] | Hele intervallet ligger på den forkerte side og uden for [−δ, δ] | Ellers, også når den sande værdi ligger på grænsen. Simulering kan ikke skelne < fra ≤ |
| `a != b` | Som "falsk" for `==` | Som "sand" for `==` | Ellers |

z = 4 vælges, fordi der er 10 udsagn pr. opgave. Med z = 2 ville et af dem ofte være forkert ved et tilfælde. Skriv det kort i noterne.

### 5.4 Fordelingspåstande ved simulering

- Kontinuert påstået fordeling: KS-afstand D mellem den empiriske CDF og den påståede CDF. Sikkert falsk, hvis D > 0.005 + 2/√N. Sikkert sand, hvis D + 2/√N ≤ 0.005. Ellers i tvivl.
- Diskret påstået fordeling: største afvigelse mellem simuleret og påstået PMF over værdierne, med samme logik. Værdier uden for den påståede værdimængde med positiv frekvens giver sikkert falsk (fx `Y - X ~ Poisson(1)`, hvor Y − X kan være negativ).
- Vis altid en lille tabel med simuleret mod påstået E, Var og to–tre fraktiler, så Kenan kan se *hvorfor* (fx "variansen er 2, ikke 4").

### 5.5 Hvad der vises for hver påstand

Kolonner: nr, påstand (KaTeX via `to_tex()`), venstre side, højre side, ± usikkerhed (4·SE), dom, grundlag. Dommen står som tekst ("sikkert sand", "sikkert falsk", "i tvivl", "kan ikke tjekkes"). Farve må kun understøtte teksten (gråtonetjek). Ved "i tvivl" og "kan ikke tjekkes" skrives en kort grund og et forslag ("regn den eksakt i hånden", "angiv den fælles fordeling").

## 6. Udsagn med parametre

Gælder både parametre i scenariet (fx θ ukendt) og påstande som "for alle s > 0" (Sommer 2026, Opg 3 (6): U = sX − Y og V = X + sY er positivt korrelerede, hvis s > 0).

- Afprøv faste værdier, der dækker området:
  - (0, ∞): 0.01, 0.1, 0.5, 1, 2, 5, 10, 100
  - (0, 1): 0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99
  - heltal n ≥ 1: 1, 2, 5, 10, 100, 1000
- **Samlet dom:**
  - **Sikkert falsk**, hvis mindst én værdi giver sikkert falsk. Den værdi vises som modeksempel ("falsk for s = 1: Cov(U, V) = −2").
  - **"Sand for alle afprøvede værdier"**, hvis alle giver sikkert sand. Teksten skal sige tydeligt, at det **ikke er et bevis**, og liste værdierne.
  - **I tvivl** ellers, med en tabel pr. værdi.
- Grænseværdipåstande ("når n er meget stor", "lim Binomial(n, 1/n) = Poisson(1)") afprøves for stigende n, og tendensen vises i en tabel. Dommen må højst være "sand for alle afprøvede værdier".

## 6b. Udsagn om hændelser (lavet 1.1.2027)

Sommer 2025, Opg 4: kun nogle sandsynligheder er kendt (P(A) = 0.6, P(B) = 0.2, P(A ∩ B) = 0.05, P(C) = 0.25), og et udsagn er korrekt, hvis det **nødvendigvis** gælder. Kiderlens facit: 1, 3, 4, 6, 10.

- Scenariet starter med `events: A, B, C` (højst 4). Uden den linje kører alt som før.
- `R/solvers_vaerktoej_mc_haendelser.R` (præfiks `mce_`): 2ᵏ atomer med sandsynligheder ≥ 0 og sum 1. Forudsætningerne er lineære bånd. Min og max af et lineært udtryk findes eksakt i polytopens hjørner (basisløsninger med `combn` og `qr`, slackvariable til uligheder, `qr` fjerner afhængige rækker). Ingen simulering.
- Teksten parses med en hvidliste (`mce_translate`, `mce_check`) og køres aldrig. ∪ ∩ ∅ ⊂ ⊆ \ ᶜ, `or`/`and`/`not`, `union()`, `intersect()`, `A^c`, `P(A | B)`, `if … then`, `subset`, `disjoint()`, `partition()`, `independent()`, `all outcomes positive`. "and" uden for parenteser binder udsagn sammen, inde i P() er det ∩. `-` mellem hændelser er mængdedifferens.
- Tom mængde ≠ nulmængde: subset, disjoint, `== empty`, `A == B` og partition kræver, at atomerne er **tomme** (antaget i scenariet eller sandsynlighed 0 med "all outcomes positive"). `!= empty` og `not subset` følger af et positivt minimum.
- P(A | B) mod et tal c bliver P(A ∩ B) − c·P(B) og kræver P(B) > 0. Uafhængighed er lineær, når den ene sandsynlighed er fast; ellers søges et modeksempel i hjørner og midtpunkter, og findes intet, er dommen "uncertain".
- Domme: sand (gælder altid), ikke_noedv ("not necessarily true", med modeksempel), falsk (gælder aldrig), tvivl. En umulig betingelse i `if` giver "vacuously true", et umuligt scenarie en fejl.
- Tests: `test-mc-haendelser.R`.

## 7. Hvad værktøjet ikke kan, og hvordan det siges

| Type | Eksempel | Svar fra værktøjet |
|---|---|---|
| Begrebsudsagn | "P-værdien er sandsynligheden for at H₀ er korrekt" (V24/25 Opg 7), "Y kan tolkes som antal forsøg indtil anden succes" | Kan ikke skrives som påstand. Noten "Multiple choice: typiske fælder" bruges i stedet |
| Ukendt fælles fordeling | Sommer 2026, Opg 3 (9) | "Kan ikke tjekkes: fælles fordeling ikke givet". Foreslå Bayes i hånden |
| "Gælder altid" for vilkårlige variable/kæder | Sommer 2023, Opg 4 (U vilkårlig diskret), Sommer 2025, Opg 10 | Venter på modeksempeljagten |
| Markovkæde-udsagn med given P | Sommer 2024, Opg 8 | Lavet 1.1.2027: `markov:` med matricen eller pile, `start:` og `states:`. Generelle udsagn: Sommer 2025 Opg 10 og Vinter 2025/26 Opg 9 |

Opsummeringen nederst lister kun **sikkert sande** udsagn som svar. "I tvivl" og "kan ikke tjekkes" listes separat, så Kenan ved, hvad han selv skal afgøre.

## 8. Testcases (skrives først)

Facit herunder er regnet i hånden af Claude i chatten. Tjek dem mod de officielle løsninger, hvis Kenan har dem, før de låses i `tests/testthat/test-mc.R`. "Ikke tjekbar" betyder, at testen forventer status "kan ikke tjekkes", eller at udsagnet ikke indtastes.

**Vinter 2022/23, Opg 6** (normalfordelte, se afsnit 2). Sande: 3, 7, 9.
Ekstra krav: 8 skal være *sikkert falsk* (eksakt Cov = 0, ikke "i tvivl"). 9 skal være *sikkert sand* via momentmotoren.

**Vinter 2023/24, Opg 6.** `X ~ Poisson(1)`, `Y ~ Poisson(2)`, uafhængige. Sande: 5, 8, 9, 10.

| Nr | Påstand | Forventet |
|---|---|---|
| 1 | `P(X == 0) == 0` | falsk |
| 2 | — | ikke tjekbar (begreb) |
| 3 | `P(X > s + t | X > s) == P(X > t)` med s, t heltal ≥ 1 | falsk (modeksempel s = t = 1) |
| 4 | `E(X^2) == 1` | falsk (2) |
| 5 | `P(Y == 1 | Y <= 1) == 2/3` | sand |
| 6 | `samme(X, Y/2)` | falsk |
| 7 | `Y - X ~ Poisson(1)` | falsk |
| 8 | `P(X + Y == 0) == exp(-3)` | sand |
| 9 | `E(4^X) == exp(3)` | sand |
| 10 | `Zn ~ Binomial(n, 1/n)`, `P(Zn == z)` mod `dpois(z, 1)` for stigende n | sand for alle afprøvede værdier |

**Vinter 2024/25, Opg 3.** `X ~ N(0, 1)`, `Y ~ N(0, 1)`, uafhængige. Sande: 1, 2, 8, 9, 10.

| Nr | Påstand | Forventet |
|---|---|---|
| 1 | `E(X^4 * cos(Y)) == E(X^4) * E(cos(Y))` | sand |
| 2 | `E(X^2 * Y^2) == 1` | sand |
| 3 | `E((2 + X^3)/(1 + Y^4)) == (2 + E(X^3))/(1 + E(Y^4))` | falsk |
| 4 | `Var(2*X - Y) == 3` | falsk (5) |
| 5 | `cor(X, Y) > 0` | falsk |
| 6 | `Cov(X + 2, Y + 3) == Cov(X, Y) + Cov(X, 3) + Cov(2, Y) + 6` | falsk (0 mod 6) |
| 7 | `P(X <= 0 eller Y >= 0) == P(X <= 0) * P(Y >= 0)` | falsk |
| 8 | `P(X > 7) == P(Y <= -7)` | sand (eksakt, `pnorm`) |
| 9 | `P(X*Y > 0 | Y > 0) == 1/2` | sand |
| 10 | `kontinuert(X^2 + Y^2)` | sand |

**Sommer 2026, Opg 3.** `X ~ Poisson(1)`, `Y ~ Poisson(3)`, `Z ~ Binomial(2, 1/2)`, kun X og Y uafhængige. Sande: 4, 7, 8, 9, 10.

| Nr | Påstand | Forventet |
|---|---|---|
| 1 | `P(3*X == Y) == 1` | falsk |
| 2 | `P(X > 0) > P(Z > 0)` | falsk (0.632 mod 0.75) |
| 3 | `E(X^2) == 1` | falsk |
| 4 | `E((X - 1)^2 * Y) == 3` | sand |
| 5 | `Var(3*X + 33) == Var(Y)` | falsk (9 mod 3) |
| 6 | `parameter s > 0`, `Cov(s*X - Y, X + s*Y) > 0` | falsk, modeksempel (Cov = −2s) |
| 7 | `P(X + Y == 0) == exp(-4)` | sand |
| 8 | `P(X + Y > 5 | Y == 5) == 1 - exp(-1)` | sand |
| 9 | (kræver fælles fordeling af X og Z) | kan ikke tjekkes. Sand i hånden: 1 − e/6 |
| 10 | `parameter n heltal >= 1`, `P(mean_n(Y, n) > 2) > 0.9` for store n | sand for alle afprøvede store n (eksakt: n·Ȳ ~ Poisson(3n)) |

**Sommer 2026, Opg 5.** `X ~ cdf(x^3/8, 0, 2)`, `Y = ifelse(X <= 1, 1, 0)`, `Z = X^3`. Sande: 2, 3, 4, 5, 8, 9.

| Nr | Påstand | Forventet |
|---|---|---|
| 1 | `R(X) == (0, Inf)` | falsk |
| 2 | `kontinuert(X)` | sand |
| 3 | `E(X) == 3/2` | sand |
| 4 | `P(X <= 1 | X >= 1) == 0` | sand (eksakt, én kontinuert variabel) |
| 5 | `P(X > 1/2 | X <= 3/2) == 26/27` | sand |
| 6 | `Y ~ Bernoulli(1/2)` | falsk (1/8) |
| 7 | `P(Y == Y^2) == 1/32` | falsk (1) |
| 8 | `Z ~ Uniform(0, 8)` | sand |
| 9 | `E(X/Z) >= 0.5` | sand (0.75) |
| 10 | `mean_n(X, n) ~ N(0, 1)` for stor n | falsk (gennemsnittet går mod 1.5) |

**Sommer 2025, Opg 5** (simultan tabel, tester opremsningsmotoren). Tabel: rækker X = 0, 1, 2 og søjler Y = −1, 0, 2 med p = (0.5, 0, 0.14 / 0.04, 0.2, 0.08 / 0.03, 0.01, 0). `Z = X * abs(Y)`, `W = -log((1 + X^3)/(5 + X^2))`. Sande: 1, 5, 10.

| Nr | Påstand | Forventet |
|---|---|---|
| 1 | `P(Y == -1) == 0.57` | sand |
| 2 | `P(X == 1 | Y == 0) < 0.9` | falsk (0.952) |
| 3 | `P(X == 2 eller Y == -1) < 0.5` | falsk (0.58) |
| 4 | `uafh(X, Y)` | falsk |
| 5 | `X ~ Binomial(2, 0.2)` | sand |
| 6 | `Cov(X, Y) < 0` | falsk (0.112) |
| 7 | `R(Z) == {0, 1, 2, 4}` | falsk (R_Z = {0, 1, 2}) |
| 8 | `P(Z == Z^2) < 0.8` | falsk (0.89) |
| 9 | `P(Y == 2 | Z == 2) >= 0.75` | falsk (0.727) |
| 10 | `diskret(W)` | sand |

**Enhedstests af dommen** (uden simulering, med kunstige d, SE og δ):

- d = 0.001, SE = 0.0005, δ = 0.0005 → i tvivl (eksemplet 0.250 mod 0.251).
- d = 0, SE = 0 (eksakt), `>` → sikkert falsk.
- d = 0.4, SE = 0.001 → `==` sikkert falsk og `>` sikkert sand.
- Samme seed giver samme resultat to gange (determinisme).

## 9. Faser

Hver fase: tests først, så kode, så tests igen, og commit og push til `main`. Efter fase 2 og fase 5 skal Kenan se resultatet, før der arbejdes videre.

| Fase | Indhold | Filer |
|---|---|---|
| 0 | Læs `R/utils_dists.R`, `R/utils_input.R` (`SAFE_FUNS`, `make_fun_vars`), kovarians-solveren (`mp_of`, `mp_expect`), kapitel 5's tabelparser og simuleringssiden. Notér, hvad der kan genbruges. Skriv testfilen med alle testcases fra afsnit 8 (de fejler) | `tests/testthat/test-mc.R` |
| 1 | Parser for scenarie og påstande: datastrukturer, danske fejlbeskeder, uafhængighedstjek, `eller`/`og`, `min` → `pmin` | `R/solvers_mc.R` (funktioner med præfiks `mc_`) |
| 2 | Simuleringsmotor (cache, seed, batch-SE), δ-regler og dommen på tre niveauer. **Vis Kenan dommen på V22/23 Opg 6 som tabel i chatten, og spørg om reglerne (z = 4, δ) føles rigtige** | `R/solvers_mc.R` |
| 3 | Eksakte motorer i rækkefølgen opremsning → normal-lineær → momenter → summer → én kontinuert variabel, med `basis` på resultatet | `R/solvers_mc.R` |
| 4 | Fordelingspåstande (eksakt og KS/PMF ved simulering), prædikaterne `uafh`, `samme`, `kontinuert`, `diskret`, `R()` | `R/solvers_mc.R` |
| 5 | Parametre (afsnit 6), herunder `mean_n` og stigende n | `R/solvers_mc.R` |
| 6 | Siden: `calc_page` med scenarie som tekstfelt, udsagn som rækker med nummer og "+ Tilføj udsagn" (genbrug `question_rows_ui`), intet hovedsvar (`res$main <- 0`), en lille tabel "Sådan skrives udsagn", resultattabel med `res$table_caption` og opsummeringen nederst. V22/23 Opg 6 er udfyldt som eksempel. Plot (valgfrit, "Tegn plot") for fordelingspåstande: histogram mod påstået tæthed/PMF. **Screenshot til Kenan, gennemgang efter fremgangsmåden i `CLAUDE.md`** | `R/mod_mc.R`, `R/registry.R` |
| 7 | Registrering under Værktøjer som "Multiple choice-tjek", `qt()`-søgeord ("list alle korrekte udsagn", "multiple choice", "udsagn"), noten "Multiple choice: typiske fælder" (χ² og t fra normalfordelte, lineære kombinationer, Poisson-summer, P(A ∪ B) mod P(A)P(B), Cov med konstanter, Var(aX + b), fortolkning af CI og p-værdi, type I/II-fejl, s² unbiased men ikke MLE) samt forklaringen af de tre niveauer | `R/registry.R`, `notes/10-multiple-choice.md` |
| 8 | Opdater `CLAUDE.md`: statustabellen, arkitekturtabellen, målt tidsforbrug, og flyt modeksempeljagten til "Mangler" med henvisning til Markovkæde-modulet | `CLAUDE.md` |

## 10. Spørgsmål til Kenan undervejs

1. Notationen for "eller", "og" og "givet" i `P()` (konflikten med kapitel 5's tabel), før fase 1 låses.
2. Efter fase 2: føles z = 4 og δ-reglerne rigtige, eller giver de for mange "i tvivl"?
3. Efter fase 6: skal opsummeringen også vise "sikkert falske", så hele svaret kan krydstjekkes?

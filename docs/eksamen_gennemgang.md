# Gennemgang af de gamle eksamenssæt med værktøjet

Startet 13.11.2026, opdateret 14.11.2026. Alle 18 sæt (vinter 2017/18 til sommer 2026) og ugesedlerne 1–10 er læst.
Hver opgavetype er prøvet på værktøjet. Hvor værktøjet manglede en metode, er den bygget og lagt ind som test
med facit (regnet uafhængigt, typisk med R's egne funktioner eller `lm()`).

## Opgavetype → side

| Opgavetype | Side | Status | Tests (eksamensopgaver) |
|---|---|---|---|
| Hændelser, Bayes, terninger | 1 Sandsynlighed | Virker | `test-kap1-2.R` |
| Diskrete standardfordelinger, egen PMF | 3 Diskrete | Virker | `test-kap3.R` |
| Kontinuerte, egen tæthed, transformation | 4 Kontinuerte | Virker | `test-kap4.R` |
| ⌈X⌉ for X ~ Exponential(λ) er Geometric, P(K > 7 \| X > 6) | 4 → Transformation (`ceiling(x)`) | Bygget 14.11 | V23/24 Opg 8, S26 Opg 10 |
| Simultan PMF og tæthed, kovarians, total varians | 5 To variable | Virker | `test-kap5.R` |
| Min, maks, summer, CLT | 6 og 7 | Virker | `test-kap6-7.R` |
| t-test, z-test, KI, pivot | 8 Inferens | Virker | `test-kap8.R` |
| Bias og MSE, lineære estimatorer | 8 → Estimatorer og MLE | Virker | `test-kap8.R` |
| Bias og MSE, når Xᵢ har en egen tæthed | 8 → Estimatorer og MLE (Egen tæthed) | Bygget 14.11 | V18/19 Opg 6, S23 Opg 5 |
| MLE for egen tæthed, generelt n | 8 → Estimatorer og MLE | Virker, nu også (x − θ)² | S26 Opg 8 og Afleveringsopgave 10 |
| MLE for en PMF givet som tabel i θ | 8 → Estimatorer og MLE (PMF som tabel) | Bygget 14.11 | V20/21 Opg 8, V21/22 Opg 5, S22 Opg 8 |
| Simpel lineær regression | 8 → Simpel lineær regression | Bygget 14.11 | S20 Opg 6, V20/21 Opg 7, S22 Opg 9, V22/23 Opg 7, V23/24 Opg 8, S25 Opg 8 |
| Test med kritisk værdi c, type II-fejl og styrke | 8 → Test med kritisk værdi og styrke | Bygget 14.11 | V18/19 Opg 7, V19/20 Opg 5, V20/21 Opg 9, V21/22 Opg 6, S25 Opg 7 |
| Markovkæder (alle delspørgsmål) | 11 Markov | Bygget 14.11 | Alle 21 Markovopgaver, se `test-kap11.R` |
| Simulering og Monte Carlo | Værktøjer → Simulering | Virker | `test-vaerktoejer.R` |
| Multiple choice | Værktøjer → Multiple choice-tjek | Virker (uden Markov-udsagn) | `test-mc.R` |

## Stadig åbent

| Opgave | Hvad mangler | Omgåelse i dag |
|---|---|---|
| V24/25 Opg 10.2 | Middelventetid som formel i p, (1 + p + p²)/p³ | Siden regner med et tal for p. Prøv flere værdier og genkend formlen |
| V20/21 Opg 11 | Fordelingen af U₁/U₂ for uafhængige uniforme | Simultan tæthed → P(U₁/U₂ ≤ z) som dobbeltintegral, ét z ad gangen |
| S21 Opg 9 | Konstanter som 8/(15π) genkendes ikke altid | Tallet står som decimal |
| S24 Opg 5.1 | Simultan tæthed med symbolsk θ | Regn med et tal for θ |
| S25 Opg 11 | Stykvis tæthed (to forskrifter) | Skriv tætheden med betingelser, fx `(x < 1)*x + (x >= 1)*(2 - x)` |
| Multiple choice | Udsagn om Markovkæder | Brug Markovsiden til hvert udsagn |
| Ugesedler 1–8 | Ikke gennemgået opgave for opgave (9 og 10 er) | – |

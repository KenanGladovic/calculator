# Gennemgang af de gamle eksamenssæt med værktøjet

Startet 13.11.2026, opdateret 14.11.2026. Svarene er tjekket mod Kiderlens facitliste 21.12.2026: af 272 delspørgsmål giver værktøjet 250 direkte, 18 delvist og 4 ikke (detaljer i `docs/historik.md`). Alle 18 sæt (vinter 2017/18 til sommer 2026) og ugesedlerne 1–14 er læst (11–14 tilføjet 24.11.2026).
Hver opgavetype er prøvet på værktøjet. Hvor værktøjet manglede en metode, er den bygget og lagt ind som test
med facit (regnet uafhængigt, typisk med R's egne funktioner eller `lm()`).

## Opgavetype → side

| Opgavetype | Side | Status | Tests (eksamensopgaver) |
|---|---|---|---|
| Hændelser, Bayes, terninger | 1 Sandsynlighed | Virker | `test-kap1-2.R` |
| Diskrete standardfordelinger, egen PMF | 3 Diskrete | Virker | `test-kap3.R` |
| Kontinuerte, egen tæthed, transformation | 4 Kontinuerte | Virker | `test-kap4.R` |
| ⌈X⌉ for X ~ Exponential(λ) er Geometric, P(K > 7 \| X > 6) | 4 → Transformation (`ceiling(x)`) | Bygget 14.11 | S23 Opg 8, S26 Opg 10 |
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

## Begrænsninger (markeret på siden Eksamenssæt)

21 opgaver kan ikke løses helt med værktøjet. På siden står en boks med "Kan ikke løses med værktøjet" (hele opgaven) eller "Skal delvist regnes i hånden" (en del), og opgavelisten viser "· i hånden" eller "· delvist i hånden". Teksten står i `graense` i `R/eksamen_vejledning.R`.

| Slags | Opgaver |
|---|---|
| Hele opgaven i hånden (teori) | V24/25 Opg 7, S25 Opg 10 |
| Svar som formel i en parameter | V17/18 Opg 4, V20/21 Opg 10, V21/22 Opg 11, V23/24 Opg 10, S24 Opg 5.1, V24/25 Opg 10.2 |
| Model eller lov skal opstilles i hånden | V17/18 Opg 8, V19/20 Opg 1 og 5.1, V21/22 Opg 2.3, S22 Opg 2, V20/21 Opg 11 |
| Alle mellemregninger kræves | V18/19 Opg 3, V20/21 Opg 3 |
| Enkelte multiple choice-udsagn | S23 Opg 4, V24/25 Opg 5, S25 Opg 4, S26 Opg 3 og 5 |

Rettet 15.11.2026, så værktøjet løser dem helt: V23/24 Opg 5.2 (E[1/Z] på Egen tæthed), V23/24 Opg 7.2 (interval for p med Xᵢ/3), V24/25 Opg 1.2 (Lommeregneren med pbinom, som før gav en rå R-fejl) og V24/25 Opg 11 (Simultan tæthed i stedet for multiple choice).

## Stadig åbent

| Opgave | Hvad mangler | Omgåelse i dag |
|---|---|---|
| V24/25 Opg 10.2 | Middelventetid som formel i p, (1 + p + p²)/p³ | Siden regner med et tal for p. Prøv flere værdier og genkend formlen |
| V20/21 Opg 11 | Fordelingen af U₁/U₂ for uafhængige uniforme | Simultan tæthed → P(U₁/U₂ ≤ z) som dobbeltintegral, ét z ad gangen |
| S21 Opg 9 | Konstanter som 8/(15π) genkendes ikke altid | Tallet står som decimal |
| S24 Opg 5.1 | Simultan tæthed med symbolsk θ | Regn med et tal for θ |
| V19/20 Opg 5.1 | Cov(X₁, X̄) = 2/n som formel i n (ikke dækket ved facit-tjekket) | Regn i hånden med bilineariteten |
| V20/21 Opg 4 | f_Y for Y = X³ med normalfordelt X (ikke dækket ved facit-tjekket) | Transformation med tal; tjek formlen i hånden |
| S25 Opg 11 | Stykvis tæthed (to forskrifter) | Skriv tætheden med betingelser, fx `(x < 1)*x + (x >= 1)*(2 - x)` |
| Multiple choice | Udsagn om Markovkæder | Brug Markovsiden til hvert udsagn |
| Ugesedler 1–10 | Gennemgået opgave for opgave 15.11.2026, se siden Ugesedler | Beviser og formler i et bogstav regnes i hånden |

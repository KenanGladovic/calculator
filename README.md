# Eksamensberegner – sandsynlighedsteori og statistik

Et lokalt Shiny-værktøj til kurset *Introduktion til sandsynlighedsteori og statistik* (Aarhus Universitet, lærebog: Pishro-Nik).
Det viser svar, mellemregninger til afskrift i hånden, R-kode og noter. Det kører uden internet og uden AI.

## Første gang (med internet)

1. Installér R (og gerne RStudio).
2. Kør `setup.R` én gang. Den installerer pakkerne `shiny`, `bslib` og `testthat`.

## Start

- **Windows**: dobbeltklik `start_windows.bat`
- **R eller RStudio**: kør `shiny::runApp(launch.browser = TRUE)` fra projektmappen, eller åbn `app.R` og tryk *Run App*

Test før eksamen: slå wifi fra, start appen og regn et par gamle opgaver.

## Tests

```r
testthat::test_dir("tests/testthat")   # ca. 650 forventninger mod facit fra bogen og gamle eksamenssæt
lintr::lint_dir("R")                   # skal give 0 fund
```

## Struktur

| Mappe/fil | Indhold |
|---|---|
| `app.R` | Starter appen. Menuen bygges ud fra `R/registry.R` |
| `R/registry.R` | Alle sider og deres opgavetyper, samlet ét sted |
| `R/solvers_kapN_*.R` | Beregningerne til siderne i kapitel N. Rene funktioner, der returnerer svar, trin og R-kode |
| `R/solvers_vaerktoej_*.R` | Beregningerne til siderne under Værktøjer |
| `R/motor_*.R` | Fælles regnemaskineri: symbolsk regning, stamfunktioner, genkendelse af fordelinger, områder og multiple choice |
| `R/mod_*.R` | Shiny-siderne (input og visning) |
| `R/utils_*.R`, `R/ui_helpers.R` | Indlæsning af input, formatering af tal og TeX, visning af resultater |
| `notes/*.md` | Noterne. `## Overskrift {#id}` giver et afsnit, der kan søges i |
| `www/` | KaTeX (lokalt), CSS og JavaScript |
| `tests/testthat/` | Én testfil pr. kapitel og en fælles `helper.R` |
| `docs/` | Detaljer om siderne, gamle eksamensopgaver fordelt på emner og historik |
| `CLAUDE.md` | Projektets regler: eksamensregler, pensum, arkitektur, design og arbejdsgang |

## Tilføj en ny side

1. Skriv tests med facit i `tests/testthat/test-kapN.R`.
2. Skriv en solver i `R/solvers_kapN_emne.R`, der returnerer `new_result(answers, steps, code, ...)`.
3. Lav et modul med `calc_page()` og `bind_result()` i `R/mod_kap….R` (se `mod_komb_ui` i `R/mod_kap1_2.R` for et kort eksempel).
4. Tilføj siden med `reg_page(...)` i `R/registry.R`. Så kommer den selv med i menuen, på forsiden og i søgningen.
5. Skriv noter i `notes/`, og beskriv siden i `docs/sider.md`.

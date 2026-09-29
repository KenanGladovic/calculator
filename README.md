# Eksamensberegner – sandsynlighedsteori og statistik

Et lokalt Shiny-værktøj til kurset *Introduktion til sandsynlighedsteori og statistik* (Pishro-Nik).
Det viser svar, mellemregninger til afskrift i hånden, R-kode og noter. Det kører uden internet og uden AI.

## Første gang (med internet)

1. Installér R (og gerne RStudio).
2. Kør `setup.R` én gang. Den installerer pakkerne `shiny`, `bslib` og `testthat`.

## Start

- **Windows**: dobbeltklik `start_windows.bat`
- **Mac**: dobbeltklik `start_mac.command` (første gang: højreklik → Åbn)
- **RStudio**: åbn `app.R` og tryk *Run App*

Test før eksamen: slå wifi fra, start appen og regn et par gamle opgaver.

## Tests

```r
testthat::test_dir("tests/testthat")
```

## Struktur

| Mappe/fil | Indhold |
|---|---|
| `app.R` | Menuen og hvilke moduler der vises |
| `R/solvers_*.R` | Selve beregningerne. Rene funktioner, der returnerer svar, trin og R-kode |
| `R/mod_*.R` | Shiny-sider (input og visning) |
| `R/utils_*.R` | Indlæsning af input, formatering af tal og TeX, visning af resultater |
| `notes/*.md` | Noterne. `## Overskrift {#id}` giver et afsnit, der kan søges i |
| `www/` | KaTeX (lokalt), CSS og JavaScript |
| `tests/testthat/` | Tests mod kendte værdier |

## Tilføj et nyt kapitel

1. Skriv en solver i `R/solvers_kap5.R`, der returnerer `new_result(answers, steps, code, ...)`.
2. Skriv tests for den i `tests/testthat/`.
3. Lav et modul med `calc_page()` og `bind_result()` (se `R/mod_kap1_2.R` for et kort eksempel).
4. Tilføj siden i `app.R` med `nav_panel(..., value = "unikt-navn")`.
5. Skriv noter i `notes/05-....md`.

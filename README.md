# Eksamensberegner – sandsynlighedsteori og statistik

Lokal R Shiny-app til *Introduktion til sandsynlighedsteori og statistik* (AU). Giver svar, mellemregninger til afskrift, R-kode og noter. Kører offline og er ren, deterministisk R uden AI.

## Kom i gang

Kræver R ≥ 4.1. RStudio er valgfrit.

```bash
git clone https://github.com/KenanGladovic/calculator.git   # eller Code → Download ZIP
```

**Installation** (én gang, kræver internet): kør `setup_mac.command` / `setup_windows.bat`, eller i R:

```r
install.packages(c("shiny", "bslib"))
```

**Start** (offline): dobbeltklik `start_mac.command` / `start_windows.bat`. Appen åbner i browseren; luk terminalvinduet for at stoppe den. Startscripts installerer intet.

Ved første kørsel kan Gatekeeper/SmartScreen blokere scriptet: *Systemindstillinger → Anonymitet og sikkerhed → Åbn alligevel* på macOS, *Flere oplysninger → Kør alligevel* på Windows.

### Alternativer

```r
# R / RStudio Console
setwd("sti/til/calculator")   # brug / også på Windows
shiny::runApp(launch.browser = TRUE)
```

```bash
# Terminal (macOS) / kommandoprompt (Windows)
cd sti/til/calculator
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

Brug ikke `source("app.R")`: `runApp()` på projektmappen er det, der indlæser `R/`. Er `Rscript` ikke på PATH (Windows), så brug den fulde sti, fx `"C:\Program Files\R\R-4.x.x\bin\Rscript.exe"`.

### Eksamen og indhold

- Test appen med wifi slået fra før eksamen. Den laver ingen netværkskald. Tjek selv reglerne for hjælpemidler.
- PDF'er (bog, ugesedler, eksamenssæt) er ikke i repoet. Alt virker uden dem undtagen linket "Open the whole set as PDF".
- Onlineudgave til øvning: https://kenan910.shinyapps.io/eksamensberegner/

## Til udvikling

### Tests

```r
install.packages(c("testthat", "lintr"))  # kun første gang
testthat::test_dir("tests/testthat")   # 1241 forventninger mod facit fra bogen, ugesedlerne og gamle eksamenssæt
lintr::lint_dir("R")                   # kræver install.packages("lintr")
```

### Struktur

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
| `www/` | KaTeX (lokalt), CSS, JavaScript og billederne af eksamensopgaverne (`www/opgaver/`) |
| `tests/testthat/` | Én testfil pr. kapitel og en fælles `helper.R` |
| `tools/` | Udviklingsværktøjer: sidetjek og screenshots i Chrome (`*.mjs`), udgivelse på shinyapps.io, ombrydning af lange linjer |
| `docs/` | Detaljer om siderne, gamle eksamensopgaver fordelt på emner, gennemgangen af eksamenssættene og historik |
| `CLAUDE.md` | Projektets regler: eksamensregler, pensum, arkitektur, design og arbejdsgang |

### Tilføj en ny side

1. Skriv tests med facit i `tests/testthat/test-kapN.R`.
2. Skriv en solver i `R/solvers_kapN_emne.R`, der returnerer `new_result(answers, steps, code, ...)`.
3. Lav et modul med `calc_page()` og `bind_result()` i `R/mod_kap….R` (se `mod_komb_ui` i `R/mod_kap1_2.R` for et kort eksempel).
4. Tilføj siden med `reg_page(...)` i `R/registry.R`. Så kommer den selv med i menuen, på forsiden og i søgningen.
5. Skriv noter i `notes/`, og beskriv siden i `docs/sider.md`.

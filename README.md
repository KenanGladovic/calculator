# Eksamensberegner – sandsynlighedsteori og statistik

Et lokalt Shiny-værktøj til kurset *Introduktion til sandsynlighedsteori og statistik* (Aarhus Universitet, lærebog: Pishro-Nik).
Det viser svar, mellemregninger til afskrift i hånden, R-kode og noter. Det kører uden internet og uden AI.

## Kom i gang

Du skal bruge internet første gang. Bagefter virker værktøjet helt uden internet.

### 1. Installer R

Hent R fra https://cran.r-project.org og installer det med standardindstillingerne.
- **Mac:** vælg "Download R for macOS". Har din Mac en M-chip (M1, M2 …), skal du tage udgaven til Apple silicon (arm64). Ellers tager du Intel-udgaven (x86_64).
- **Windows:** vælg "Download R for Windows" og så "base".

RStudio behøver du ikke, men det skader ikke at have det.

### 2. Hent projektet

Klik på den grønne knap **Code** øverst på GitHub-siden og vælg **Download ZIP**. Pak ZIP-filen ud et sted, du kan finde igen, fx i Dokumenter. Kan du git, virker `git clone https://github.com/KenanGladovic/calculator.git` også.

### 3. Installer pakkerne (én gang, med internet)

Værktøjet bruger to R-pakker, **shiny** og **bslib**. Dobbeltklik på `setup_mac.command` (Mac) eller `setup_windows.bat` (Windows). Der åbner et sort vindue, som henter og installerer pakkerne. Det tager et par minutter. Når der står "Færdig", kan du lukke vinduet.

Du kan også installere dem selv i R eller RStudio:

```r
install.packages(c("shiny", "bslib"))
```

### 4. Start værktøjet

| | Mac | Windows |
|---|---|---|
| Dobbeltklik på | `start_mac.command` | `start_windows.bat` |
| Første gang | macOS siger måske, at filen ikke kan åbnes, fordi udvikleren ikke er kendt. Åbn **Systemindstillinger → Anonymitet og sikkerhed**, rul ned og klik **Åbn alligevel**. Dobbeltklik så igen | Windows viser måske "Windows beskyttede din pc". Klik **Flere oplysninger → Kør alligevel** |

Første gang du åbner en af filerne (også setup-filen), kan Mac eller Windows spørge som ovenfor.

Der åbner et sort vindue (Terminal eller kommandoprompt), og værktøjet åbner i din browser. Startfilen installerer aldrig noget. Lukker vinduet med det samme, eller kommer der en fejl, mangler pakkerne sikkert: kør setup-filen først.

- **Lad det sorte vindue stå åbent**, mens du bruger værktøjet. Luk det for at stoppe værktøjet.
- Startfilen bruger ikke internettet, så det er den, du bruger til eksamen.

### Andre måder at starte det på

Virker dobbeltklik ikke, kan du starte værktøjet fra RStudio eller fra en terminal. Stien skal være der, hvor du har lagt projektmappen. Har du hentet ZIP-filen, hedder mappen typisk `calculator-main`. Har du ikke kørt setup-filen, så kør først `install.packages(c("shiny", "bslib"))` i RStudio's **Console**. Det skal kun gøres én gang.

#### I RStudio (Mac og Windows)

Skriv i fanen **Console** (linjen starter med `>`):

```r
setwd("~/Documents/calculator-main")              # Mac
setwd("C:/Users/DitNavn/Documents/calculator-main")  # Windows: brug / og ikke \
shiny::runApp(launch.browser = TRUE)
```

Du kan også vælge mappen med **Session → Set Working Directory → Choose Directory…** og så køre `shiny::runApp(launch.browser = TRUE)`.

Du stopper appen med den røde **Stop**-knap eller med **Esc**.

#### I Terminal (Mac)

```bash
cd ~/Documents/calculator-main
Rscript -e 'shiny::runApp(launch.browser = TRUE)'
```

#### I kommandoprompten (Windows)

```bat
cd %USERPROFILE%\Documents\calculator-main
Rscript -e "shiny::runApp(launch.browser = TRUE)"
```

Siger Windows, at `Rscript` ikke findes, så skriv hele stien, fx `"C:\Program Files\R\R-4.5.1\bin\Rscript.exe"` (tallet er din R-version).

Du stopper appen med **Ctrl+C** eller ved at lukke vinduet.

> [!WARNING]
> **Console og Terminal er ikke det samme.** R-kode (`setwd(...)`, `shiny::runApp(...)`) skal i RStudio's **Console**. Skriver du den i fanen **Terminal** eller i Mac's Terminal, kommer der `command not found` eller `syntax error`. I Terminal bruges `cd` i stedet for `setwd`, og R startes med `Rscript -e '...'`.

> [!TIP]
> Brug **ikke** `source("app.R")`. Det er `runApp()` på projektmappen, der indlæser alle filerne i `R/`.

### Til eksamen

Prøv værktøjet med wifi slået fra inden eksamen: start det, og regn et par gamle opgaver under **Course problems → Exam sets**. Værktøjet bruger ingen internetforbindelse og ingen AI. Tjek selv eksamensreglerne for dit hold.

### Hvad er med

Værktøjet har en side pr. opgavetype fra kursets kapitler, noter, gamle eksamenssæt med billeder og vejledning, og ugesedlerne. Bogen, ugesedlerne og eksamenssættene som PDF er ikke med. Derfor mangler linket "Open the whole set as PDF" på siden Exam sets; resten virker.

En onlineudgave til øvning ligger på https://kenan910.shinyapps.io/eksamensberegner/.

## Til udvikling

### Tests

```r
install.packages(c("testthat", "lintr"))  # kun første gang
testthat::test_dir("tests/testthat")   # 1233 forventninger mod facit fra bogen, ugesedlerne og gamle eksamenssæt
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

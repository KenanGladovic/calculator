# Læg appen på shinyapps.io, så andre kan prøve den i en browser
#
# Første gang (én gang pr. computer):
#   install.packages("rsconnect")
#   rsconnect::setAccountInfo(name = "...", token = "...", secret = "...")
#     (kopiér linjen fra shinyapps.io → Account → Tokens → Show → Show secret)
# Derefter, fra projektmappen:
#   source("tools/deploy_shinyapps.R")      i RStudio
#   Rscript tools/deploy_shinyapps.R         i en terminal
#
# Kun det, appen skal bruge, kommer med: app.R, R/, notes/ og www/. Bogen, ugesedlerne og eksamenssættene som PDF
# (Dokumenter/, EksamensætOpdelt/) kommer aldrig med. Billederne af eksamensopgaverne (www/opgaver/, ca. 32 MB) er
# klippet ud af kursets eksamenssæt og kommer med, så siden Eksamenssæt viser opgaverne. Alle med linket kan se dem.
# Sæt MED_OPGAVEBILLEDER til FALSE for at lade dem være; så henviser siden til eksamenssættet på Brightspace.
# Billederne findes kun lokalt (de er ikke på GitHub) og laves med python -X utf8 tools/klip_opgaver.py.

MED_OPGAVEBILLEDER <- TRUE
APP_NAVN <- "eksamensberegner"   # adressen bliver https://<konto>.shinyapps.io/eksamensberegner/

if (!file.exists("app.R")) stop("Kør scriptet fra projektmappen (der hvor app.R ligger).", call. = FALSE)
if (!requireNamespace("rsconnect", quietly = TRUE)) {
  stop("Installér først rsconnect: install.packages(\"rsconnect\")", call. = FALSE)
}
if (!nrow(rsconnect::accounts())) {
  stop("Ingen shinyapps.io-konto er sat op. Kør rsconnect::setAccountInfo(...) fra shinyapps.io → Account → Tokens.",
       call. = FALSE)
}

filer <- c("app.R",
           list.files("R", pattern = "\\.R$", full.names = TRUE),
           list.files("notes", pattern = "\\.md$", full.names = TRUE),
           list.files("www", recursive = TRUE, full.names = TRUE))
if (!MED_OPGAVEBILLEDER) filer <- filer[!startsWith(filer, "www/opgaver/")]
if (MED_OPGAVEBILLEDER && !file.exists("www/opgaver/opgaver.csv")) {
  warning("www/opgaver/ mangler, så siden Eksamenssæt viser ingen opgavebilleder. Kør python -X utf8 tools/klip_opgaver.py først.",
          call. = FALSE)
}
cat(sprintf("Sender %d filer (%.1f MB)\n", length(filer), sum(file.size(filer)) / 1e6))

rsconnect::deployApp(appDir = ".", appFiles = filer, appName = APP_NAVN, appTitle = "Eksamensberegner",
                     forceUpdate = TRUE, launch.browser = TRUE)

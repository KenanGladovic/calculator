#!/bin/bash
# Dobbeltklik for at starte Eksamensberegneren på Mac.
# Første gang installeres de pakker, der mangler (kræver internet). Bagefter virker den uden internet.
cd "$(dirname "$0")"
RSCRIPT="$(command -v Rscript)"
[ -z "$RSCRIPT" ] && [ -x /Library/Frameworks/R.framework/Resources/bin/Rscript ] &&
  RSCRIPT=/Library/Frameworks/R.framework/Resources/bin/Rscript
if [ -z "$RSCRIPT" ]; then
  echo "Kunne ikke finde R. Installer R fra https://cran.r-project.org og prøv igen."
  read -n 1 -s -r -p "Tryk på en tast for at lukke."
  exit 1
fi
echo "Starter Eksamensberegneren. Luk dette vindue for at stoppe den."
"$RSCRIPT" -e "source('setup.R'); shiny::runApp(launch.browser = TRUE)" || read -n 1 -s -r -p "Tryk på en tast for at lukke."

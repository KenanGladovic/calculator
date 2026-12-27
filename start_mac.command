#!/bin/bash
# Dobbeltklik for at starte Eksamensberegneren på Mac.
# Installerer intet. Mangler shiny eller bslib, så kør setup_mac.command først (med internet).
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
"$RSCRIPT" -e "shiny::runApp(launch.browser = TRUE)" || {
  echo "Værktøjet kunne ikke starte. Mangler pakkerne, så kør setup_mac.command én gang (med internet)."
  read -n 1 -s -r -p "Tryk på en tast for at lukke."
}

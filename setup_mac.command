#!/bin/bash
# Dobbeltklik én gang (med internet) for at installere de pakker, Eksamensberegneren bruger.
# Til eksamen bruges kun start_mac.command, som intet installerer.
cd "$(dirname "$0")"
RSCRIPT="$(command -v Rscript)"
[ -z "$RSCRIPT" ] && [ -x /Library/Frameworks/R.framework/Resources/bin/Rscript ] &&
  RSCRIPT=/Library/Frameworks/R.framework/Resources/bin/Rscript
if [ -z "$RSCRIPT" ]; then
  echo "Kunne ikke finde R. Installer R fra https://cran.r-project.org og prøv igen."
  read -n 1 -s -r -p "Tryk på en tast for at lukke."
  exit 1
fi
"$RSCRIPT" setup.R && echo "Færdig. Start værktøjet med start_mac.command."
read -n 1 -s -r -p "Tryk på en tast for at lukke."

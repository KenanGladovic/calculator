#!/bin/bash
# Dobbeltklik for at starte Eksamensberegneren på Mac.
cd "$(dirname "$0")"
Rscript -e 'shiny::runApp(launch.browser = TRUE)'

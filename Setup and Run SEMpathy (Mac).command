#!/bin/bash
set -e
cd "$(dirname "$0")"
if ! command -v Rscript >/dev/null 2>&1; then
  echo "R was not found. Install R from https://cran.r-project.org/ and run this file again."
  read -r -p "Press Return to close..."
  exit 1
fi
Rscript --vanilla install_dependencies.R
Rscript --vanilla -e 'options(shiny.launch.browser = TRUE); source("app.R", chdir = TRUE)'

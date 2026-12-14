#!/bin/bash
set -e
cd "$(dirname "$0")"

pause_and_exit() {
  read -r -p "Press Return to close..." _
  exit 1
}

if ! command -v Rscript >/dev/null 2>&1; then
  echo "R was not found on this Mac."
  echo "Install R from https://cran.r-project.org/bin/macosx/ (choose the .pkg for your Mac), then run this file again."
  pause_and_exit
fi

echo "SEMpathy - checking R and required packages"

if ! Rscript --vanilla -e 'if (getRversion() < "4.1.0") quit(status = 1) else quit(status = 0)' >/dev/null 2>&1; then
  VERSION_TEXT=$(Rscript --vanilla -e 'cat(as.character(getRversion()))' 2>/dev/null)
  echo "SEMpathy requires R 4.1 or newer; found ${VERSION_TEXT:-an older version}."
  echo "Install a current version from https://cran.r-project.org/bin/macosx/ and run this file again."
  pause_and_exit
fi

echo "Installing any missing packages (first run can take several minutes)..."
if ! Rscript --vanilla install_dependencies.R; then
  echo ""
  echo "Package setup failed. Review the R messages above and run this file again."
  echo "If you see compiler errors, install the Xcode Command Line Tools by running:"
  echo "    xcode-select --install"
  echo "then run this file again."
  pause_and_exit
fi

echo "Starting SEMpathy. Keep this window open while you work."

LAUNCH_SCRIPT="$(mktemp -t 'sempathy-launch.XXXXXX')"
trap 'rm -f "$LAUNCH_SCRIPT"' EXIT
cat > "$LAUNCH_SCRIPT" << 'EOF'
options(shiny.launch.browser = TRUE)
app <- source("app.R", chdir = TRUE)$value
shiny::runApp(app)
EOF

if ! Rscript --vanilla "$LAUNCH_SCRIPT"; then
  echo ""
  echo "SEMpathy exited with an error. Review the R messages above."
  pause_and_exit
fi

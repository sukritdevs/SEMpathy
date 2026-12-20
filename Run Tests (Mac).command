#!/bin/bash
# ============================================================
#  Run Tests (macOS)
#
#  Double-click this file in Finder. It runs the automated test
#  suite (tests/testthat.R) against whatever R installation and
#  packages are already on this Mac — if "Setup and Run SEMpathy
#  (Mac).command" already works here, this will too, no extra
#  install step needed.
#
#  Results are printed in this window AND written to
#  tests/last_test_run.log, so they can be reviewed afterward
#  without needing this Terminal window open.
#
#  First run only: macOS may refuse to open this file with a
#  "cannot be opened because it is from an unidentified
#  developer" warning. If that happens, right-click (or
#  Control-click) the file in Finder, choose "Open", then
#  confirm "Open" in the dialog that appears. You only need to
#  do this once.
# ============================================================

set -uo pipefail

# Always operate from the folder this script lives in (the project root),
# regardless of where it was double-clicked from.
cd "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

banner() {
    echo ""
    echo "============================================================"
    echo "  $1"
    echo "============================================================"
    echo ""
}

pause_and_exit() {
    echo ""
    read -r -p "Press Return to close this window..." _
    exit "$1"
}

banner "SEMpathy - Automated Test Suite (macOS)"

# ── Find Rscript ─────────────────────────────────────────────────────────────
find_rscript() {
    if command -v Rscript >/dev/null 2>&1; then
        command -v Rscript
        return 0
    fi
    for candidate in \
        "/opt/homebrew/bin/Rscript" \
        "/usr/local/bin/Rscript" \
        "/Library/Frameworks/R.framework/Resources/bin/Rscript"; do
        if [ -x "$candidate" ]; then
            echo "$candidate"
            return 0
        fi
    done
    return 1
}

RSCRIPT="$(find_rscript || true)"

if [ -z "$RSCRIPT" ]; then
    echo "R was not found on this Mac."
    echo "Run 'Setup and Run SEMpathy (Mac).command' first to install R and the required packages."
    pause_and_exit 1
fi

echo "Using R at: $RSCRIPT"
echo ""

"$RSCRIPT" tests/testthat.R
TEST_EXIT=$?

echo ""
echo "Full results were also written to: tests/last_test_run.log"

pause_and_exit "$TEST_EXIT"

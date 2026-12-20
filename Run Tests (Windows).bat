@echo off
REM ============================================================
REM  Run Tests (Windows)
REM
REM  Double-click this file. It runs the automated test suite
REM  (tests/testthat.R) against whatever R installation and
REM  packages are already on this computer - if "Setup and Run
REM  SEMpathy (Windows).bat" already works here, this will too, no
REM  extra install step needed.
REM
REM  Results are printed in this window AND written to
REM  tests\last_test_run.log, so they can be reviewed afterward
REM  without needing this window open.
REM
REM  All the real work happens in run_tests.ps1, which sits next
REM  to this file. You should not need to edit either file.
REM ============================================================

title SEMpathy - Test Suite
cd /d "%~dp0"

if not exist "%~dp0run_tests.ps1" (
    echo Could not find run_tests.ps1 next to this file.
    echo Please make sure both files stay together in the same folder.
    echo.
    pause
    exit /b 1
)

powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0run_tests.ps1"

echo.
pause

#requires -Version 5.0
<#
    run_tests.ps1
    --------------
    Helper script for "Run Tests (Windows).bat".

    Runs the automated test suite (tests/testthat.R) against whatever R
    installation and packages are already on this machine — no install step,
    since if you can run the app here, you already have everything the tests
    need. Writes a full copy of the results to tests/last_test_run.log so the
    output can be reviewed even by someone not sitting at this console.

    You should not normally need to run this file directly - double-click
    "Run Tests (Windows).bat" instead, which calls this script.
#>

$ErrorActionPreference = "Stop"

function Write-Banner($text) {
    Write-Host ""
    Write-Host ("=" * 64)
    Write-Host "  $text"
    Write-Host ("=" * 64)
    Write-Host ""
}

function Pause-AndExit($code) {
    Write-Host ""
    Read-Host "Press Enter to close this window"
    exit $code
}

# Always operate from the folder this script lives in (the project root),
# regardless of where it was launched from.
$ProjectRoot = Split-Path -Parent $MyInvocation.MyCommand.Path
Set-Location $ProjectRoot

Write-Banner "SEMpathy - Automated Test Suite (Windows)"

# --- Find Rscript.exe ---------------------------------------------------------
function Find-Rscript {
    $cmd = Get-Command Rscript.exe -ErrorAction SilentlyContinue
    if ($cmd) { return $cmd.Source }

    $regPaths = @(
        "HKLM:\SOFTWARE\R-core\R",
        "HKLM:\SOFTWARE\WOW6432Node\R-core\R",
        "HKCU:\SOFTWARE\R-core\R"
    )
    foreach ($regPath in $regPaths) {
        try {
            if (Test-Path $regPath) {
                $installPath = (Get-ItemProperty -Path $regPath -ErrorAction Stop).InstallPath
                if ($installPath) {
                    $candidate = Join-Path $installPath "bin\Rscript.exe"
                    if (Test-Path $candidate) { return $candidate }
                }
                Get-ChildItem $regPath -ErrorAction SilentlyContinue | ForEach-Object {
                    $ip = (Get-ItemProperty -Path $_.PSPath -ErrorAction SilentlyContinue).InstallPath
                    if ($ip) {
                        $candidate = Join-Path $ip "bin\Rscript.exe"
                        if (Test-Path $candidate) { return $candidate }
                    }
                }
            }
        } catch { }
    }

    $roots = @("C:\Program Files\R", "C:\Program Files (x86)\R")
    foreach ($root in $roots) {
        if (Test-Path $root) {
            $versions = Get-ChildItem $root -Directory -ErrorAction SilentlyContinue |
                Sort-Object Name -Descending
            foreach ($v in $versions) {
                $candidate = Join-Path $v.FullName "bin\Rscript.exe"
                if (Test-Path $candidate) { return $candidate }
            }
        }
    }

    return $null
}

$Rscript = Find-Rscript

if (-not $Rscript) {
    Write-Host "R was not found on this computer."
    Write-Host "Run 'Setup and Run SEMpathy (Windows).bat' first to install R and the required packages."
    Pause-AndExit 1
}

Write-Host "Using R at: $Rscript"
Write-Host ""

& $Rscript "tests/testthat.R"
$testExit = $LASTEXITCODE

Write-Host ""
Write-Host "Full results were also written to: tests\last_test_run.log"

Pause-AndExit $testExit

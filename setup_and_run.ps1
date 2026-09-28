$ErrorActionPreference = "Stop"
$ProgressPreference = "SilentlyContinue"
$ProjectRoot = Split-Path -Parent $MyInvocation.MyCommand.Path
Set-Location $ProjectRoot

function Find-Rscript {
  $command = Get-Command Rscript.exe -ErrorAction SilentlyContinue
  if ($command) { return $command.Source }

  $candidates = @()
  if ($env:R_HOME) { $candidates += (Join-Path $env:R_HOME "bin\Rscript.exe") }
  foreach ($key in @("HKLM:\SOFTWARE\R-core\R", "HKLM:\SOFTWARE\WOW6432Node\R-core\R", "HKCU:\SOFTWARE\R-core\R")) {
    if (-not (Test-Path $key)) { continue }
    try {
      $entries = @((Get-ItemProperty -Path $key -ErrorAction Stop))
      $entries += @(Get-ChildItem -Path $key -ErrorAction SilentlyContinue | ForEach-Object { Get-ItemProperty -Path $_.PSPath -ErrorAction SilentlyContinue })
      foreach ($entry in $entries) {
        if ($entry.InstallPath) { $candidates += (Join-Path $entry.InstallPath "bin\Rscript.exe") }
      }
    } catch { }
  }
  foreach ($base in @("$env:ProgramFiles\R", "${env:ProgramFiles(x86)}\R")) {
    if (Test-Path $base) {
      $candidates += Get-ChildItem -LiteralPath $base -Directory -ErrorAction SilentlyContinue |
        Sort-Object Name -Descending |
        ForEach-Object { Join-Path $_.FullName "bin\Rscript.exe" }
    }
  }
  foreach ($candidate in $candidates) {
    if ($candidate -and (Test-Path -LiteralPath $candidate)) { return $candidate }
  }
  return $null
}

Write-Host "SEMpathy - checking R and required packages" -ForegroundColor Cyan
$Rscript = Find-Rscript
if (-not $Rscript) {
  Write-Error "R was not found. Install R from https://cran.r-project.org/bin/windows/base/ and run this launcher again."
}
Write-Host "Using $Rscript"

$versionText = (& $Rscript --vanilla -e 'cat(as.character(getRversion()))' | Select-Object -Last 1).Trim()
if ($LASTEXITCODE -ne 0) { Write-Error "Could not read the installed R version." }
if ([version]$versionText -lt [version]"4.1.0") { Write-Error "SEMpathy requires R 4.1 or newer; found $versionText." }

Write-Host "Installing any missing packages (first run can take several minutes)..." -ForegroundColor Yellow
& $Rscript --vanilla (Join-Path $ProjectRoot "install_dependencies.R")
if ($LASTEXITCODE -ne 0) { Write-Error "Package setup failed. Review the R messages and run this launcher again." }

Write-Host "Starting SEMpathy. Keep this window open while you work." -ForegroundColor Green
$StartupLog = Join-Path $env:TEMP ("sempathy-startup-" + (Get-Date -Format "yyyyMMdd-HHmmss") + ".log")
Write-Host "R startup output is also being saved to $StartupLog" -ForegroundColor DarkGray

# Written to a temp .R file (instead of passed via -e) because PowerShell can
# strip embedded double quotes when building the argument list for a native
# executable, which otherwise turns source("app.R", ...) into an unquoted
# (and invalid) source(app.R, ...) call.
$LaunchScript = Join-Path $env:TEMP ("sempathy-launch-" + (Get-Date -Format "yyyyMMdd-HHmmss") + ".R")
$LaunchCode = @'
options(shiny.launch.browser = TRUE)
app <- source("app.R", chdir = TRUE)$value
shiny::runApp(app)
'@
# ASCII (no BOM) because Windows PowerShell's UTF8 encoding writes a byte-order
# mark that R's parser rejects with "unexpected input".
[System.IO.File]::WriteAllText($LaunchScript, $LaunchCode, [System.Text.Encoding]::ASCII)

try {
  & $Rscript --vanilla $LaunchScript 2>&1 | Tee-Object -FilePath $StartupLog
  $RExitCode = $LASTEXITCODE
} finally {
  Remove-Item -LiteralPath $LaunchScript -ErrorAction SilentlyContinue
}
if ($RExitCode -ne 0) {
  Write-Error "SEMpathy exited with R code $RExitCode. Full R output: $StartupLog"
}

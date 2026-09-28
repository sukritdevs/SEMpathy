@echo off
title SEMpathy - Setup and Launch
cd /d "%~dp0"
powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0setup_and_run.ps1"
if errorlevel 1 (
  echo.
  echo SEMpathy stopped because setup or launch failed. Review the messages above.
  pause
  exit /b 1
)

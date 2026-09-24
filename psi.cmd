@echo off
setlocal EnableDelayedExpansion
rem Forward to PowerShell so paths with parentheses (e.g. C:\Users\Name(work)\...) work.
set "SCRIPT=%~dp0psi.ps1"
powershell -NoProfile -ExecutionPolicy Bypass -File "!SCRIPT!" %*
exit /b %ERRORLEVEL%

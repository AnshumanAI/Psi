@echo off
setlocal DisableDelayedExpansion
rem Forward to PowerShell so paths with parentheses (e.g. C:\Users\Name(work)\...) work.
powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0psi.ps1" %*
exit /b %ERRORLEVEL%

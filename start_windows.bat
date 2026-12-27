@echo off
cd /d "%~dp0"
set "RSCRIPT="
where Rscript >nul 2>nul && set "RSCRIPT=Rscript"
if not defined RSCRIPT (
  for /d %%D in ("%ProgramFiles%\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT (
  for /d %%D in ("%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
)
if not defined RSCRIPT (
  echo Kunne ikke finde R. Start i stedet appen fra R-konsollen med shiny::runApp^(^).
  pause
  exit /b 1
)
REM shiny.autoreload genindlaeser appen, naar en fil gemmes. Kun til udvikling, kan fjernes inden eksamen.
"%RSCRIPT%" -e "options(shiny.autoreload = TRUE); shiny::runApp('.', launch.browser = TRUE)"
if errorlevel 1 pause
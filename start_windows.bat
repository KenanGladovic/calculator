@echo off
REM Dobbeltklik for at starte Eksamensberegneren paa Windows.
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
  echo Kunne ikke finde R. Installer R fra https://cran.r-project.org og proev igen.
  pause
  exit /b 1
)
REM Installerer intet. Mangler shiny eller bslib, saa koer setup_windows.bat foerst (med internet).
echo Starter Eksamensberegneren. Luk dette vindue for at stoppe den.
"%RSCRIPT%" -e "shiny::runApp('.', launch.browser = TRUE)"
if errorlevel 1 (
  echo Vaerktoejet kunne ikke starte. Mangler pakkerne, saa koer setup_windows.bat een gang ^(med internet^).
  pause
)

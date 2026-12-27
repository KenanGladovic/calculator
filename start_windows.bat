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
REM Foerste gang installeres de pakker, der mangler (kraever internet). Bagefter virker den uden internet.
echo Starter Eksamensberegneren. Luk dette vindue for at stoppe den.
"%RSCRIPT%" -e "source('setup.R'); shiny::runApp('.', launch.browser = TRUE)"
if errorlevel 1 pause

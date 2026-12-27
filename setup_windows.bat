@echo off
REM Dobbeltklik een gang (med internet) for at installere de pakker, Eksamensberegneren bruger.
REM Til eksamen bruges kun start_windows.bat, som intet installerer.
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
"%RSCRIPT%" setup.R && echo Faerdig. Start vaerktoejet med start_windows.bat.
pause

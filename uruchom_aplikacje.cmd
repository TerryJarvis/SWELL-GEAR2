@echo off
setlocal
cd /d "%~dp0"
if /i "%LANG%"=="C.UTF-8" set "LANG=Polish_Poland.utf8"
if /i "%LC_ALL%"=="C.UTF-8" set "LC_ALL=Polish_Poland.utf8"
if defined SWELL_RSCRIPT if exist "%SWELL_RSCRIPT%" goto run
set "SWELL_RSCRIPT="
for %%F in (Rscript.exe) do set "SWELL_RSCRIPT=%%~$PATH:F"
if defined SWELL_RSCRIPT goto run
for /d %%D in ("%LOCALAPPDATA%\Programs\R\R-*" "%ProgramFiles%\R\R-*") do (
  if exist "%%D\bin\Rscript.exe" set "SWELL_RSCRIPT=%%D\bin\Rscript.exe"
)
if defined SWELL_RSCRIPT goto run
echo Nie znaleziono Rscript.exe. Zainstaluj R lub ustaw zmienna SWELL_RSCRIPT.
echo Instrukcja jest w pliku README.md.
pause
exit /b 1

:run
if /i "%~1"=="--check" (
  "%SWELL_RSCRIPT%" --vanilla -e "app <- source('app.R', encoding='UTF-8'); stopifnot(inherits(app$value, 'shiny.appobj')); cat('SWELL-GEAR OK\n')"
  exit /b
)
echo Uruchamianie SWELL-GEAR. Aby zatrzymac serwer, nacisnij Ctrl+C.
"%SWELL_RSCRIPT%" --vanilla -e "shiny::runApp('.', host='127.0.0.1', launch.browser=TRUE)"
if errorlevel 1 pause
endlocal

@echo off
cd /d "%~dp0"
echo Zatrzymywanie ewentualnej poprzedniej instancji na porcie 8787...
for /f "tokens=5" %%a in ('netstat -aon ^| findstr ":8787 " ^| findstr "LISTENING"') do taskkill /F /PID %%a >nul 2>&1

echo Uruchamianie aplikacji SWELL-GEAR w przegladarce...
echo Aby zatrzymac serwer, nacisnij Ctrl + C lub zamknij to okno.
echo.
"C:\Program Files\R\R-4.6.1\bin\Rscript.exe" -e "options(shiny.autoreload = TRUE); shiny::runApp('.', port = 8787, launch.browser = TRUE)"
pause

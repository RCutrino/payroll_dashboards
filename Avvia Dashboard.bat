
@echo off
setlocal
title Dashboard Buste Paga

:: ==================================================
:: DASHBOARD BUSTE PAGA
:: ==================================================

:: Posizionamento nella cartella del BAT
cd /d "%~dp0"

echo.
echo ============================================
echo          DASHBOARD BUSTE PAGA
echo ============================================
echo.
echo Ricerca di R in corso...

set "RSCRIPT="

:: 1. Ricerca nel PATH
where Rscript.exe >nul 2>&1
if not errorlevel 1 (
    set "RSCRIPT=Rscript.exe"
    goto :trovato
)

:: 2. Ricerca nel registro Windows (64 bit)
call :cerca_reg "HKLM\SOFTWARE\R-core\R" "/reg:64"
if defined RSCRIPT goto :trovato

:: 3. Ricerca nel registro Windows (32 bit)
call :cerca_reg "HKLM\SOFTWARE\R-core\R" "/reg:32"
if defined RSCRIPT goto :trovato

:: 4. Ricerca per utente corrente
call :cerca_reg "HKCU\SOFTWARE\R-core\R" ""
if defined RSCRIPT goto :trovato

:: 5. Ricerca nelle cartelle standard
set "R_BASE=C:\Program Files\R"

if exist "%R_BASE%" (
    for /f "delims=" %%D in ('dir "%R_BASE%" /b /ad /o-n 2^>nul') do (
        if exist "%R_BASE%\%%D\bin\Rscript.exe" (
            set "RSCRIPT=%R_BASE%\%%D\bin\Rscript.exe"
            goto :trovato
        )
        if exist "%R_BASE%\%%D\bin\x64\Rscript.exe" (
            set "RSCRIPT=%R_BASE%\%%D\bin\x64\Rscript.exe"
            goto :trovato
        )
    )
)

:: R non trovato
echo.
echo [ERRORE] R non risulta installato.
echo Scarica R da:
echo https://cran.r-project.org/
echo.
pause
exit /b 1


:: ==================================================
:: FUNZIONE DI RICERCA NEL REGISTRO
:: ==================================================
:cerca_reg

set "R_HOME="

for /f "tokens=2,*" %%A in ('reg query "%~1" /v InstallPath %~2 2^>nul') do (
    if /i "%%A"=="REG_SZ" set "R_HOME=%%B"
    if /i "%%A"=="REG_EXPAND_SZ" set "R_HOME=%%B"
)

if defined R_HOME (
    if exist "%R_HOME%\bin\Rscript.exe" (
        set "RSCRIPT=%R_HOME%\bin\Rscript.exe"
    )
    if not defined RSCRIPT (
        if exist "%R_HOME%\bin\x64\Rscript.exe" (
            set "RSCRIPT=%R_HOME%\bin\x64\Rscript.exe"
        )
    )
)

exit /b


:: ==================================================
:: AVVIO DASHBOARD
:: ==================================================
:trovato

echo.
echo R trovato:
echo %RSCRIPT%
echo.

:: Controllo file app.R
if not exist "%~dp0app.R" (
    echo [ERRORE] File app.R non trovato.
    echo Verifica la cartella di installazione.
    echo.
    pause
    exit /b 1
)

echo Verifica e installazione dei pacchetti...
echo.

:: Verifica Shiny, installazione se necessario e avvio
"%RSCRIPT%" -e "options(repos = c(CRAN = 'https://cloud.r-project.org')); if (!requireNamespace('shiny', quietly = TRUE)) install.packages('shiny'); if (!requireNamespace('shiny', quietly = TRUE)) stop('Impossibile installare Shiny'); shiny::runApp('.', launch.browser = TRUE)"

set "EXITCODE=%ERRORLEVEL%"

echo.
if not "%EXITCODE%"=="0" (
    echo [ERRORE] La dashboard si e' arrestata.
    echo Codice errore: %EXITCODE%
) else (
    echo Dashboard terminata correttamente.
)

echo.
pause
exit /b %EXITCODE%

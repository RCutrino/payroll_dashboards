@echo off
title Dashboard Buste Paga

:: Si posiziona nella cartella dove si trova questo file, cosi' i percorsi
:: relativi (dati\buste_paga, dati\store.parquet) funzionano sempre,
:: indipendentemente da dove viene lanciato il doppio click.
cd /d "%~dp0"

echo ============================================
echo   DASHBOARD BUSTE PAGA
echo ============================================
echo.
echo Cerco R sul tuo computer...

set "RSCRIPT="

:: 1) Se Rscript e' gia' nel PATH di sistema, usalo direttamente.
where Rscript >nul 2>nul
if %ERRORLEVEL%==0 (
    set "RSCRIPT=Rscript"
    goto :trovato
)

:: 2) Cerca nel registro di Windows: l'installer di R vi scrive il percorso
::    dell'ultima versione installata (sia per tutti gli utenti, sia per
::    il solo utente corrente).
set "R_HOME="
for /f "tokens=2*" %%A in ('reg query "HKLM\SOFTWARE\R-core\R" /v InstallPath /reg:64 2^>nul') do set "R_HOME=%%B"
if not defined R_HOME (
    for /f "tokens=2*" %%A in ('reg query "HKCU\SOFTWARE\R-core\R" /v InstallPath 2^>nul') do set "R_HOME=%%B"
)
if defined R_HOME (
    if exist "%R_HOME%\bin\Rscript.exe" (
        set "RSCRIPT=%R_HOME%\bin\Rscript.exe"
        goto :trovato
    )
)

:: 3) Ultimo tentativo: cartella standard di R per Windows, prendendo la
::    prima versione trovata (ordine alfabetico inverso).
set "R_BASE=C:\Program Files\R"
if exist "%R_BASE%" (
    for /f "delims=" %%D in ('dir "%R_BASE%" /b /ad /o-n') do (
        if exist "%R_BASE%\%%D\bin\Rscript.exe" (
            set "RSCRIPT=%R_BASE%\%%D\bin\Rscript.exe"
            goto :trovato
        )
    )
)

:: 4) Non trovato: avvisa e ferma.
echo.
echo [ERRORE] Non trovo R installato su questo computer.
echo Installa R da https://cran.r-project.org/ e riprova.
echo.
pause
exit /b 1

:trovato
echo Trovato: %RSCRIPT%
echo.
echo Avvio la dashboard... si aprira' automaticamente nel browser tra qualche
echo secondo (la prima volta puo' volerci un po' di piu').
echo.
echo NON CHIUDERE questa finestra finche' stai usando la dashboard.
echo Per chiuderla: chiudi semplicemente questa finestra, oppure premi CTRL+C.
echo.

"%RSCRIPT%" -e "shiny::runApp('app.R', launch.browser = TRUE)"

echo.
echo La dashboard si e' fermata.
pause
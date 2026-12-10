@echo off
setlocal EnableExtensions DisableDelayedExpansion
cd /d "%~dp0"
set "MBA_RSCRIPT=%RSCRIPT_EXE%"
if defined MBA_RSCRIPT goto check_r
if defined R_HOME if exist "%R_HOME%\bin\Rscript.exe" set "MBA_RSCRIPT=%R_HOME%\bin\Rscript.exe"
if defined MBA_RSCRIPT goto check_r
for /f "delims=" %%I in ('where Rscript.exe 2^>nul') do if not defined MBA_RSCRIPT set "MBA_RSCRIPT=%%I"
if defined MBA_RSCRIPT goto check_r
for /f "delims=" %%I in ('dir /b /ad /o-n "%ProgramFiles%\R\R-*" 2^>nul') do if not defined MBA_RSCRIPT if exist "%ProgramFiles%\R\%%I\bin\Rscript.exe" set "MBA_RSCRIPT=%ProgramFiles%\R\%%I\bin\Rscript.exe"
if defined MBA_RSCRIPT goto check_r
echo Rscript.exe was not found. Install R, add its bin folder to PATH, or set RSCRIPT_EXE.
goto failed

:check_r
"%MBA_RSCRIPT%" --vanilla -e "source('global.R', encoding='UTF-8'); assert_packages(c('shiny', 'bslib', 'DT', 'data.table', 'ggplot2', 'plotly', 'jsonlite', 'scales'))"
if errorlevel 1 (
  echo R or a required package failed verification. Run scripts\install_packages.R with Rscript.
  goto failed
)
"%MBA_RSCRIPT%" --vanilla -e "source('global.R', encoding='UTF-8'); shiny::runApp('.', launch.browser=TRUE, host='127.0.0.1')"
if errorlevel 1 goto failed
exit /b 0

:failed
echo The application could not start. See the errors above and README.md.
pause
exit /b 1

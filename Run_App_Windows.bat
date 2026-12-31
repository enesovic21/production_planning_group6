@echo off
setlocal
cd /d "%~dp0"
title Production Studio - Group 6

if not exist "app.R" (
  echo The application files were not found next to this file.
  echo Extract the whole ZIP first ^(right-click the ZIP, Extract All^), then run this file from the extracted folder.
  pause
  exit /b 1
)

set "RSCRIPT="
for /f "delims=" %%i in ('where Rscript 2^>nul') do if not defined RSCRIPT set "RSCRIPT=%%i"
if not defined RSCRIPT for /d %%d in ("%ProgramFiles%\R\R-*") do if exist "%%d\bin\Rscript.exe" set "RSCRIPT=%%d\bin\Rscript.exe"
if not defined RSCRIPT for /d %%d in ("%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%d\bin\Rscript.exe" set "RSCRIPT=%%d\bin\Rscript.exe"
if not defined RSCRIPT (
  echo R was not found on this computer.
  echo Install R from https://cloud.r-project.org and run this file again.
  pause
  exit /b 1
)

echo Using R: "%RSCRIPT%"
echo Checking the required R packages. The first start can take a few minutes and needs internet access.
"%RSCRIPT%" setup.R
if errorlevel 1 (
  echo Package installation failed. Read the messages above, check the internet connection and try again.
  pause
  exit /b 1
)

set "OPEN_BROWSER=TRUE"
if "%PP_NO_BROWSER%"=="1" set "OPEN_BROWSER=FALSE"
echo.
echo Starting Production Studio. It opens in your web browser.
echo Keep this window open while you use the app. Close it to stop the app.
"%RSCRIPT%" -e "shiny::runApp('.', launch.browser = %OPEN_BROWSER%)"
pause
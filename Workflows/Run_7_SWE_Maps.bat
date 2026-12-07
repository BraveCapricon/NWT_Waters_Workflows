@echo off
REM ==========================================================================
REM  Run_7_SWE_Maps.bat - step 7, runs "7. SWE_maps.R" (ERA5-Land SWE %% of normal maps,
REM  Mackenzie River Basin) and emails the .png + .html through Outlook
REM  (subject: Mackenzie River Basin SWE maps status).
REM
REM  - Files:  ..\Packages\snow.nwt_Pkg\data-raw\nc - Oct1-April1\
REM                                            past winters, daily SWE Oct 1 - Apr 1:
REM                                            KEPT, never downloaded
REM            data\snow nc files\current year\ current winter, your date range only:
REM                                            DELETED before each run, then downloaded fresh
REM            data\swe maps\<window>\         per-point max .csv: DELETED before each run
REM            Documents\NT_Hydrology\Figures\Monthly_Bulletins\<date>\SWE Maps\
REM                                            .png, .html, _pernorm.csv, .tif: KEPT
REM    Left-over KrigR TEMP_* files (large hourly downloads) are deleted too.
REM  - Date: one date (inside Oct 1 - Apr 1) = snapshot map for that day;
REM            two dates = max SWE over that range. No date = the script's
REM            date_start / date_end (default: snapshot of today minus 6 days).
REM              Run_7_SWE_Maps.bat
REM              Run_7_SWE_Maps.bat 2026-11-24
REM              Run_7_SWE_Maps.bat 2026-10-01 2026-11-24
REM              Run_7_SWE_Maps.bat auto
REM  - Email settings (recipients, on/off): section 1h of "7. SWE_maps.R".
REM  - Log: logs\<date>_<time>_SWE_Maps.log
REM  - Run by hand: double-click. Waits for a key at the end.
REM  - Also step 7 of Run_NWT_Workflows.bat (menu 5 or A), which calls this file.
REM  - Task Scheduler: add the argument  auto  so it does not wait, and choose
REM    "Run only when user is logged on" (Outlook and Chrome for the .png
REM    need the logged-in user).
REM  - Exit code: 0 = OK, otherwise failed.
REM ==========================================================================
setlocal

set "WF=%~dp0"
set "AUTO=0"
set "WINDOW="
for %%a in (%*) do (
  if /i "%%~a"=="auto" (set "AUTO=1") else call set "WINDOW=%%WINDOW%% %%~a"
)

set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.5.1\bin\Rscript.exe"

REM Pandoc from RStudio, so the map can be saved as a single (self-contained) HTML file
if exist "C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools\pandoc.exe" set "RSTUDIO_PANDOC=C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools"

for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd_HHmm"') do set "STAMP=%%d"
if not exist "%WF%logs" mkdir "%WF%logs"
set "LOG=%WF%logs\%STAMP%_SWE_Maps.log"

cd /d "%WF%"
title NWT SWE Maps (running)
echo [%TIME:~0,8%] SWE maps %WINDOW% ... running  (log: %LOG%)
echo     Past winters come from the archive; only the current winter is downloaded.

if not exist "%RSCRIPT%" (
  echo Rscript not found: %RSCRIPT%
  set "RC=9"
  goto done
)

REM ---- Delete yesterday's download and outputs (past water years are kept) ----
set "NC_CUR=%WF%data\snow nc files\current year"
set "NC_PAST=%WF%data\snow nc files\past years"
set "OUT=%WF%data\swe maps"
if exist "%NC_CUR%" (
  echo     Deleting previous current-year download: %NC_CUR%
  rmdir /s /q "%NC_CUR%"
)
if exist "%OUT%" (
  echo     Deleting previous outputs: %OUT%
  rmdir /s /q "%OUT%"
)
if exist "%NC_PAST%\TEMP_*" del /q "%NC_PAST%\TEMP_*"

"%RSCRIPT%" "%WF%7. SWE_maps.R" %WINDOW% > "%LOG%" 2>&1
set "RC=%ERRORLEVEL%"

REM Show the window run, problems, the email and where the files went
findstr /b /l /c:"Winter:" /c:"Current winter" /c:"Downloading" /c:"Deleting" /c:"Email sent" /c:"SWE maps done" /c:"ERROR [" /c:"Error" "%LOG%"

if "%RC%"=="0" (
  echo [%TIME:~0,8%] SWE maps ... OK
) else (
  echo [%TIME:~0,8%] SWE maps ... FAILED ^(exit code %RC%^) - see %LOG%
)

:done
title NWT SWE Maps - done (status %RC%)
if "%AUTO%"=="0" pause
exit /b %RC%

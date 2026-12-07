@echo off
REM ==========================================================================
REM  Run_8a_SWE_Map_withRivers.bat - SWE %% of normal map WITH RIVERS, emailed.
REM
REM  Two steps, one email:
REM    1. "7. SWE_maps.R"        ERA5-Land download + per-point SWE table + the
REM                              normal map (its own email is turned off here)
REM    2. SWE_map_withRivers.R   same map with the main rivers and their names,
REM                              saved as ..._rivers.png / .html and emailed
REM                              (subject: Mackenzie River Basin SWE map with rivers)
REM
REM  - Before step 1, like Run_7_SWE_Maps.bat: deletes the previous current-year
REM    download (data\snow nc files\current year\) and tables (data\swe maps\).
REM    Past winters and the maps in Monthly_Bulletins are kept.
REM  - Date: same as Run_7_SWE_Maps.bat. No date = latest ERA5-Land day.
REM              Run_8a_SWE_Map_withRivers.bat
REM              Run_8a_SWE_Map_withRivers.bat 2026-11-24
REM              Run_8a_SWE_Map_withRivers.bat 2026-10-01 2026-11-24
REM              Run_8a_SWE_Map_withRivers.bat auto
REM  - Rivers, colours, email recipients: section 1 of SWE_map_withRivers.R.
REM  - Output: Documents\NT_Hydrology\Figures\Monthly_Bulletins\<date>\SWE Maps\
REM  - Logs: logs\<date>_<time>_SWE_Rivers_1_data.log and ..._2_map.log
REM  - Run by hand: double-click. Waits for a key at the end.
REM  - Task Scheduler: add the argument  auto  so it does not wait, and choose
REM    "Run only when user is logged on" (Outlook and Chrome need the user).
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
set "LOG1=%WF%logs\%STAMP%_SWE_Rivers_1_data.log"
set "LOG2=%WF%logs\%STAMP%_SWE_Rivers_2_map.log"

cd /d "%WF%"
title NWT SWE Map with Rivers (running)

if not exist "%RSCRIPT%" (
  echo Rscript not found: %RSCRIPT%
  set "RC=9"
  goto done
)

REM ---- Delete yesterday's download and tables (past water years are kept) ----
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

REM ---- Step 1: SWE data + table ("7. SWE_maps.R", no email) ----
echo [%TIME:~0,8%] 1/2 SWE data %WINDOW% ... running  (log: %LOG1%)
set "SWE_SEND_EMAIL=FALSE"
"%RSCRIPT%" "%WF%7. SWE_maps.R" %WINDOW% > "%LOG1%" 2>&1
set "RC=%ERRORLEVEL%"
set "SWE_SEND_EMAIL="
findstr /b /l /c:"Winter:" /c:"Current winter" /c:"Downloading" /c:"SWE maps done" /c:"ERROR [" /c:"Error" "%LOG1%"
if not "%RC%"=="0" (
  echo [%TIME:~0,8%] 1/2 SWE data ... FAILED ^(exit code %RC%^) - see %LOG1%
  goto done
)
echo [%TIME:~0,8%] 1/2 SWE data ... OK

REM ---- Step 2: map with rivers + email (SWE_map_withRivers.R) ----
echo [%TIME:~0,8%] 2/2 Map with rivers ... running  (log: %LOG2%)
"%RSCRIPT%" "%WF%SWE_map_withRivers.R" > "%LOG2%" 2>&1
set "RC=%ERRORLEVEL%"
findstr /b /l /c:"SWE table:" /c:"Not found" /c:"Saved:" /c:"Email sent" /c:"SWE map with rivers done" /c:"ERROR [" /c:"Error" "%LOG2%"

if "%RC%"=="0" (
  echo [%TIME:~0,8%] 2/2 Map with rivers ... OK
) else (
  echo [%TIME:~0,8%] 2/2 Map with rivers ... FAILED ^(exit code %RC%^) - see %LOG2%
)

:done
title NWT SWE Map with Rivers - done (status %RC%)
if "%AUTO%"=="0" pause
exit /b %RC%

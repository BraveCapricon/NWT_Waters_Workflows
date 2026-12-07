@echo off
REM ==========================================================================
REM  Run_8_WSC_Gauge_Photos.bat - runs "8. WSC_Gauge_Photos.R" (downloads the
REM  newest NuPoint camera photos for the gauges listed in section 2 of the
REM  script - same gauges as 4_Daily_WL_Status.R).
REM
REM  - Gauges / tokens: section 2 of "8. WSC_Gauge_Photos.R" (pass = NA is skipped).
REM  - Photos: Documents\NT_Hydrology\Figures\WSC_Gauge_Photos\<station>\
REM            ...\WSC_Gauge_Photos\latest\  (newest photo of each gauge)
REM  - Log: logs\<date>_<time>_Gauge_Photos.log
REM  - Run by hand: double-click. Waits for a key at the end.
REM  - Task Scheduler (daily): add the argument  auto  so it does not wait.
REM  - Exit code: 0 = OK, 1 = every gauge with a token failed.
REM ==========================================================================
setlocal

set "WF=%~dp0"
set "AUTO=0"
if /i "%~1"=="auto" set "AUTO=1"

set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.5.1\bin\Rscript.exe"

for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd_HHmm"') do set "STAMP=%%d"
if not exist "%WF%logs" mkdir "%WF%logs"
set "LOG=%WF%logs\%STAMP%_Gauge_Photos.log"

cd /d "%WF%"
title NWT WSC Gauge Photos (running)
echo [%TIME:~0,8%] WSC gauge photos ... running  (log: %LOG%)

if not exist "%RSCRIPT%" (
  echo Rscript not found: %RSCRIPT%
  set "RC=9"
  goto done
)

"%RSCRIPT%" "%WF%8. WSC_Gauge_Photos.R" > "%LOG%" 2>&1
set "RC=%ERRORLEVEL%"

REM Show per-gauge results and the totals
findstr /r /c:"^  [0-9][0-9][A-Z][A-Z][0-9][0-9][0-9]" /c:"^New photos" /c:"^No token" /c:"^Failed" /c:"^ERROR \[" /c:"done in" "%LOG%"

if "%RC%"=="0" (
  echo [%TIME:~0,8%] WSC gauge photos ... OK
) else (
  echo [%TIME:~0,8%] WSC gauge photos ... FAILED ^(exit code %RC%^) - see %LOG%
)

:done
title NWT WSC Gauge Photos - done (status %RC%)
if "%AUTO%"=="0" pause
exit /b %RC%

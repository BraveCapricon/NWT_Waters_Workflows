@echo off
REM ==========================================================================
REM  Run_6_Station_Status.bat - runs 6_Station_Status.R (hydrometric station
REM  status table, Word + PDF, emailed if send_email <- TRUE in the script).
REM
REM  - Before running: type today's changes in section 1 of
REM    6_Station_Status.R (status_updates / priority_updates) and save it.
REM    With no changes it rebuilds the table from data\station_status.csv.
REM  - Log: logs\<date>_<time>_Station_Status.log
REM  - Task Scheduler: add the argument  auto  so it does not wait at the end,
REM    and choose "Run only when user is logged on" (Word and Outlook need it).
REM  - Exit code: 0 = OK, otherwise failed.
REM ==========================================================================
setlocal

set "WF=%~dp0"
set "AUTO=0"
if /i "%~1"=="auto" set "AUTO=1"

set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.5.1\bin\Rscript.exe"

for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd_HHmm"') do set "STAMP=%%d"
if not exist "%WF%logs" mkdir "%WF%logs"
set "LOG=%WF%logs\%STAMP%_Station_Status.log"

cd /d "%WF%"
title NWT Station Status (running)
echo [%TIME:~0,8%] Station status table ... running  (log: %LOG%)

if not exist "%RSCRIPT%" (
  echo Rscript not found: %RSCRIPT%
  set "RC=9"
  goto done
)

"%RSCRIPT%" "%WF%6_Station_Status.R" > "%LOG%" 2>&1
set "RC=%ERRORLEVEL%"

REM Show what changed and where the files went
findstr /b /c:"Status " /c:"Priority " /c:"No changes" /c:"Saved" /c:"Email sent" /c:"Error" "%LOG%"

if "%RC%"=="0" (
  echo [%TIME:~0,8%] Station status table ... OK
) else (
  echo [%TIME:~0,8%] Station status table ... FAILED ^(exit code %RC%^) - see %LOG%
)

:done
title NWT Station Status - done (status %RC%)
if "%AUTO%"=="0" pause
exit /b %RC%

REM stop Windows from printing every command as it runs.
@echo off
REM ==========================================================================
REM  Run_4_Daily_WL_Status.bat - runs 4_Daily_WL_Status.R (daily water level status
REM  tables for the Mackenzie River Basin, emailed through Outlook).
REM
REM  - Log: logs\<date>_<time>_WL_Status.log
REM  - Run by hand: double-click. Waits for a key at the end.
REM  - Task Scheduler (daily): add the argument  auto  so it does not wait,
REM    and choose "Run only when user is logged on" (Outlook needs the
REM    logged-in user to send the email).
REM  - Exit code: 0 = OK, 1 = failed (a FAILED email is also sent).
REM ==========================================================================
REM Keep variables local to this script
setlocal

set "WF=%~dp0"
set "AUTO=0"
if /i "%~1"=="auto" set "AUTO=1"

set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.5.1\bin\Rscript.exe"

REM   Ask PowerShell for the current date and time (e.g. 2026-11-25_1658) and saves it as STAMP.
for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd_HHmm"') do set "STAMP=%%d"
if not exist "%WF%logs" mkdir "%WF%logs"
set "LOG=%WF%logs\%STAMP%_WL_Status.log"

cd /d "%WF%"
title NWT Water Level Status (running)
echo [%TIME:~0,8%] Water level status ... running  (log: %LOG%)

if not exist "%RSCRIPT%" (
  echo Rscript not found: %RSCRIPT%
  set "RC=9"
  goto done
)

"%RSCRIPT%" "%WF%4_Daily_WL_Status.R" > "%LOG%" 2>&1
set "RC=%ERRORLEVEL%"
findstr /i /c:"ERROR [" "%LOG%"

if "%RC%"=="0" (
  echo [%TIME:~0,8%] Water level status ... OK
) else (
  echo [%TIME:~0,8%] Water level status ... FAILED ^(exit code %RC%^) - see %LOG%
)

:done
title NWT Water Level Status - done (status %RC%)
if "%AUTO%"=="0" pause
exit /b %RC%

@echo off
REM ==========================================================================
REM  Run_1_5_Freshet_Bulletin.bat - spring break-up bulletin:
REM    1_Bulletin_Update_Climate.R  (nwtclimate: update the climate data used
REM                                  by the air temperature plots)
REM    5_Freshet_Bulletin.R         (freshet: Word bulletin draft, emailed)
REM
REM  - If step 1 fails, step 5 still runs (temperature plots use the last
REM    climate update) and a warning is shown.
REM  - Arguments (any order):
REM      auto       do not wait for a key at the end (Task Scheduler)
REM      noclimate  skip step 1 (climate already updated today)
REM  - Logs: logs\<date>_<time>_Freshet\
REM  - Edit the settings at the top of 5_Freshet_Bulletin.R before each
REM    bulletin (active regions, status notes, excluded gauges).
REM  - Exit code: 0 = OK, 5 = bulletin failed, 1 = only the climate update failed.
REM ==========================================================================
setlocal

set "WF=%~dp0"
set "AUTO=0"
set "CLIMATE=1"
for %%a in (%*) do (
  if /i "%%~a"=="auto" set "AUTO=1"
  if /i "%%~a"=="noclimate" set "CLIMATE=0"
)

set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.5.1\bin\Rscript.exe"

for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd_HHmm"') do set "STAMP=%%d"
set "RUNLOG=%WF%logs\%STAMP%_Freshet"
if not exist "%RUNLOG%" mkdir "%RUNLOG%"

cd /d "%WF%"
set "STATUS=0"

if not exist "%RSCRIPT%" (
  echo Rscript not found: %RSCRIPT%
  set "STATUS=9"
  goto done
)

if "%CLIMATE%"=="0" goto bulletin
title NWT Freshet Bulletin - step 1/2: update climate
echo [%TIME:~0,8%] Step 1/2: Update climate ... running  (log: %RUNLOG%\1_update_climate.log)
"%RSCRIPT%" "%WF%1_Bulletin_Update_Climate.R" > "%RUNLOG%\1_update_climate.log" 2>&1
if errorlevel 1 (
  set "STATUS=1"
  echo [%TIME:~0,8%] Step 1/2: Update climate ... FAILED - temperature plots will use the previous climate data
) else (
  echo [%TIME:~0,8%] Step 1/2: Update climate ... OK
)

:bulletin
title NWT Freshet Bulletin - step 2/2: bulletin
echo [%TIME:~0,8%] Step 2/2: Freshet bulletin ... running  (log: %RUNLOG%\5_freshet_bulletin.log)
"%RSCRIPT%" "%WF%5_Freshet_Bulletin.R" > "%RUNLOG%\5_freshet_bulletin.log" 2>&1
if errorlevel 1 (
  set "STATUS=5"
  echo [%TIME:~0,8%] Step 2/2: Freshet bulletin ... FAILED - see 5_freshet_bulletin.log
) else (
  echo [%TIME:~0,8%] Step 2/2: Freshet bulletin ... OK
)
findstr /i /c:"ERROR [" "%RUNLOG%\5_freshet_bulletin.log"
findstr /c:"Report saved:" "%RUNLOG%\5_freshet_bulletin.log"

:done
title NWT Freshet Bulletin - done (status %STATUS%)
if "%AUTO%"=="0" pause
exit /b %STATUS%

@echo off
REM ==========================================================================
REM  Run_1_2_3_Monthly_Bulletin.bat - runs the NWT monthly bulletin workflows in order:
REM    1_Bulletin_Update_Climate.R  (nwtclimate: update the climate database)
REM    2_Bulletin_Climate.R         (hydroclim: climate plots + FTS download)
REM    3_Bulletin_Hydro.R           (hydroclim: hydrographs + GSL/GBL)
REM
REM  - Shows each step starting/finishing in this window, any errors after
REM    each step, and a final ALL STEPS OK / FAILED summary.
REM  - If step 1 fails, step 2 is skipped (it would use old climate data).
REM    Step 3 always runs (it does not use the climate data).
REM  - Logs: logs\<date>_<time>\  (summary.log + one full log per step;
REM    open the current step's log to follow it live)
REM  - Run by hand: double-click, or drag into cmd + Enter. Waits for a key
REM    at the end so you can read the result.
REM  - Task Scheduler: add the argument  auto  so it does not wait at the end.
REM  - Exit code: 0 = OK, otherwise the number of the first step that failed.
REM ==========================================================================
setlocal

set "WF=%~dp0"
set "AUTO=0"
if /i "%~1"=="auto" set "AUTO=1"

REM R installation used for the run
set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.5.1\bin\Rscript.exe"

REM Pandoc from RStudio, so the station map can be saved as a single HTML file
if exist "C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools\pandoc.exe" set "RSTUDIO_PANDOC=C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools"

REM One log folder per run
for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd_HHmm"') do set "STAMP=%%d"
for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd"') do set "TODAY=%%d"
set "RUNLOG=%WF%logs\%STAMP%"
if not exist "%RUNLOG%" mkdir "%RUNLOG%"
set "SUMMARY=%RUNLOG%\summary.log"

cd /d "%WF%"

call :say "============================================================"
call :say " NWT Monthly Bulletin - started %DATE% %TIME:~0,8%"
call :say " Logs: %RUNLOG%"
call :say "============================================================"

if not exist "%RSCRIPT%" (
  call :say "Rscript not found: %RSCRIPT%"
  set "STATUS=9"
  goto finish
)

set "STATUS=0"
set "PROBLEMS=0"

REM ---- 1. Update climate -----------------------------------------------------
call :run_step 1 "Update climate" "1_Bulletin_Update_Climate.R" "1_update_climate.log"
if errorlevel 1 goto climate_failed

REM ---- 2. Climate plots ------------------------------------------------------
call :run_step 2 "Climate plots" "2_Bulletin_Climate.R" "2_climate_plots.log"
if errorlevel 1 set "STATUS=2"
goto hydro

:climate_failed
set "STATUS=1"
call :say "    Climate update failed: skipping step 2 so no plots are made from old climate data."

:hydro
REM ---- 3. Hydro plots --------------------------------------------------------
call :run_step 3 "Hydro plots" "3_Bulletin_Hydro.R" "3_hydro_plots.log"
if errorlevel 1 if "%STATUS%"=="0" set "STATUS=3"

:finish
call :say ""
call :say "============================================================"
if "%STATUS%"=="0" if "%PROBLEMS%"=="0" (
  call :say " ALL STEPS OK  - finished %TIME:~0,8%"
  goto summary_done
)
if "%STATUS%"=="0" (
  call :say " ALL STEPS FINISHED, but some plots had errors - see the lines above"
  call :say " or summary.log in: %RUNLOG%"
) else (
  call :say " FAILED at step %STATUS%  - finished %TIME:~0,8%"
  call :say " Open the logs in: %RUNLOG%"
)
:summary_done
call :say " Figures: %USERPROFILE%\Documents\NT_Hydrology\Figures\Monthly_Bulletins\%TODAY%"
call :say "============================================================"
title NWT Bulletin - done (status %STATUS%)
if "%AUTO%"=="0" pause
exit /b %STATUS%


REM ==========================================================================
REM  :run_step <number> <name> <script> <log file>
REM ==========================================================================
:run_step
set "STEPLOG=%RUNLOG%\%~4"
title NWT Bulletin - step %~1/3: %~2 (running)
call :say ""
call :say "[%TIME:~0,8%] Step %~1/3: %~2 ... running  (live log: %~4)"
"%RSCRIPT%" "%WF%%~3" > "%STEPLOG%" 2>&1
set "RC=%ERRORLEVEL%"
REM Show any problems reported by the script (per-station errors, R errors)
findstr /i /c:"error" "%STEPLOG%" > nul
if not errorlevel 1 (
  set "PROBLEMS=1"
  echo     Problems reported in step %~1:
  findstr /i /c:"error" "%STEPLOG%"
  findstr /i /c:"error" "%STEPLOG%" >> "%SUMMARY%"
)
if "%RC%"=="0" (
  call :say "[%TIME:~0,8%] Step %~1/3: %~2 ... OK"
) else (
  call :say "[%TIME:~0,8%] Step %~1/3: %~2 ... FAILED (exit code %RC%) - see %~4"
)
exit /b %RC%


REM ==========================================================================
REM  :say <text>   - print to the window and to summary.log
REM ==========================================================================
:say
echo(%~1
echo(%~1>> "%SUMMARY%"
exit /b 0

@echo off
REM ==========================================================================
REM  Run_NWT_Workflows.bat - one launcher for all seven NWT Waters workflows:
REM    1_Bulletin_Update_Climate.R  (nwtclimate: update the climate database)
REM    2_Bulletin_Climate.R         (hydroclim: climate plots + FTS download)
REM    3_Bulletin_Hydro.R           (hydroclim: hydrographs + GSL/GBL)
REM    4_Daily_WL_Status.R          (daily water level status, emailed)
REM    5_Freshet_Bulletin.R         (freshet: Word bulletin draft, emailed)
REM    6_Station_Status.R           (station status table, Word + PDF)
REM    7. SWE_maps.R                (SWE %% of normal maps, emailed - run
REM                                  through Run_7_SWE_Maps.bat, which first
REM                                  deletes yesterday's download/outputs)
REM
REM  RUN BY HAND: double-click and pick from the menu:
REM      1 = Monthly bulletin        (steps 1, 2, 3)
REM      2 = Freshet bulletin        (steps 1, 5)
REM      3 = Daily water level status (step 4)
REM      4 = Station status table    (step 6)
REM      5 = SWE maps                (step 7)
REM      A = All, in order           (1-7, climate updated once; steps 5 and 6
REM                                   only if switched on below)
REM      C = Choose steps yourself   (type e.g.  2 3  or  4 6 7)
REM
REM  TASK SCHEDULER / COMMAND LINE: pass what to run plus  auto , e.g.
REM      Run_NWT_Workflows.bat monthly auto
REM      Run_NWT_Workflows.bat wl auto
REM      Run_NWT_Workflows.bat freshet noclimate
REM      Run_NWT_Workflows.bat 2 3 auto
REM      Run_NWT_Workflows.bat swe auto
REM    Names: monthly, freshet, wl, status, swe, all   - or step numbers 1-7.
REM    auto       do not wait for a key at the end
REM    noclimate  skip step 1 (climate already updated today)
REM    For wl / status / freshet / swe choose "Run only when user is logged on"
REM    (Word, Outlook and Chrome need the logged-in user).
REM    Step 7 from here uses the dates set in "7. SWE_maps.R" (section 1b);
REM    for other dates run Run_7_SWE_Maps.bat <date> directly.
REM
REM  ON/OFF FOR "ALL" (A / all): set ALL_FRESHET and ALL_STATUS just below
REM  the settings line further down (1 = include, 0 = leave out). This only
REM  changes A / all - picking 2, 4, freshet, status or the step numbers 5 / 6
REM  still runs them.
REM
REM  BEFORE RUNNING:
REM    step 5: edit the settings at the top of 5_Freshet_Bulletin.R
REM    step 6: type today's changes in section 1 of 6_Station_Status.R
REM
REM  Rules: if step 1 fails, step 2 is skipped (it would plot old climate
REM  data); steps 3-7 still run (step 5 uses the last climate update).
REM  Logs:  logs\<date>_<time>_steps<numbers>\  (summary.log + one log per
REM         step; open the current step's log to follow it live)
REM  Exit code: 0 = OK, otherwise the number of the first step that failed
REM             (9 = Rscript not found, 8 = nothing / something unknown chosen).
REM ==========================================================================
setlocal

REM ---- ON/OFF: include these in "All" (A / all)?  1 = yes, 0 = no -----------
REM      (e.g. outside freshet season set ALL_FRESHET=0)
set "ALL_FRESHET=1"
set "ALL_STATUS=1"
REM ----------------------------------------------------------------------------

set "WF=%~dp0"
set "AUTO=0"
set "NOCLIMATE=0"
set "BADARG="
for %%s in (1 2 3 4 5 6 7) do set "S%%s=0"

REM R installation used for the run
set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.5.1\bin\Rscript.exe"

REM Pandoc from RStudio, so the station map can be saved as a single HTML file
if exist "C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools\pandoc.exe" set "RSTUDIO_PANDOC=C:\Program Files\RStudio\resources\app\bin\quarto\bin\tools"

REM ---- What to run: arguments, or the menu -----------------------------------
for %%a in (%*) do call :parse_arg "%%~a"
if defined BADARG (
  echo Unknown argument:%BADARG%
  echo Use: monthly, freshet, wl, status, swe, all, step numbers 1-7, auto, noclimate
  set "STATUS=8"
  goto end_no_log
)
call :count_steps
if not "%TOTAL%"=="0" goto selected
if "%AUTO%"=="1" (
  echo Nothing to run: with  auto  also give monthly, freshet, wl, status, swe, all or step numbers.
  set "STATUS=8"
  goto end_no_log
)

:menu
cls
echo ============================================================
echo  NWT Waters workflows - what do you want to run?
echo ============================================================
echo   1  Monthly bulletin          (steps 1, 2, 3)
echo   2  Freshet bulletin          (steps 1, 5)
echo   3  Daily water level status  (step 4)
echo   4  Station status table      (step 6)
echo   5  SWE maps                  (step 7)
echo   A  All, in order             (steps 1-7)
echo   C  Choose steps yourself     (e.g. 2 3)
echo   Q  Quit
echo.
if "%ALL_FRESHET%"=="0" echo  Note: A leaves out step 5 (ALL_FRESHET=0 at the top of this file)
if "%ALL_STATUS%"=="0"  echo  Note: A leaves out step 6 (ALL_STATUS=0 at the top of this file)
echo  Before step 5: edit the settings at the top of 5_Freshet_Bulletin.R
echo  Before step 6: type today's changes in section 1 of 6_Station_Status.R
echo.
choice /c 12345ACQ /n /m "Your choice: "
set "PICK=%ERRORLEVEL%"
if "%PICK%"=="1" call :parse_arg monthly
if "%PICK%"=="2" call :parse_arg freshet
if "%PICK%"=="3" call :parse_arg wl
if "%PICK%"=="4" call :parse_arg status
if "%PICK%"=="5" call :parse_arg swe
if "%PICK%"=="6" call :parse_arg all
if "%PICK%"=="8" exit /b 0
if not "%PICK%"=="7" goto menu_done
set "STEPS="
set /p "STEPS=Step numbers (1-7, separated by spaces): "
if defined STEPS for %%s in (%STEPS%) do call :parse_arg "%%~s"
if defined BADARG (
  echo Not a step number:%BADARG%
  set "BADARG="
  for %%s in (1 2 3 4 5 6 7) do set "S%%s=0"
  pause
  goto menu
)
:menu_done
call :count_steps
if "%TOTAL%"=="0" goto menu

:selected
if "%NOCLIMATE%"=="1" set "S1=0"
call :count_steps
if "%TOTAL%"=="0" (
  echo Nothing left to run after  noclimate .
  set "STATUS=8"
  goto end_no_log
)

REM ---- One log folder per run ------------------------------------------------
set "TAG="
for %%s in (1 2 3 4 5 6 7) do call :add_tag %%s
for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd_HHmm"') do set "STAMP=%%d"
for /f %%d in ('powershell -NoProfile -Command "Get-Date -Format yyyy-MM-dd"') do set "TODAY=%%d"
set "RUNLOG=%WF%logs\%STAMP%_steps%TAG%"
if not exist "%RUNLOG%" mkdir "%RUNLOG%"
set "SUMMARY=%RUNLOG%\summary.log"

cd /d "%WF%"
set "STATUS=0"
set "PROBLEMS=0"
set "N=0"
set "CLIMATE_FAILED=0"

call :say "============================================================"
call :say " NWT Waters workflows (steps %TAG%) - started %DATE% %TIME:~0,8%"
call :say " Logs: %RUNLOG%"
call :say "============================================================"

if not exist "%RSCRIPT%" (
  call :say "Rscript not found: %RSCRIPT%"
  set "STATUS=9"
  goto finish
)

REM ---- 1. Update climate -----------------------------------------------------
if not "%S1%"=="1" goto step2
call :run_step 1 "Update climate" "1_Bulletin_Update_Climate.R" "1_update_climate.log"
if errorlevel 1 set "CLIMATE_FAILED=1"

:step2
REM ---- 2. Climate plots ------------------------------------------------------
if not "%S2%"=="1" goto step3
if "%CLIMATE_FAILED%"=="1" (
  set /a N+=1
  call :say ""
  call :say "    Climate update failed: skipping step 2 so no plots are made from old climate data."
  goto step3
)
call :run_step 2 "Climate plots" "2_Bulletin_Climate.R" "2_climate_plots.log"

:step3
REM ---- 3. Hydro plots --------------------------------------------------------
if "%S3%"=="1" call :run_step 3 "Hydro plots" "3_Bulletin_Hydro.R" "3_hydro_plots.log"

REM ---- 4. Daily water level status -------------------------------------------
if "%S4%"=="1" call :run_step 4 "Water level status" "4_Daily_WL_Status.R" "4_wl_status.log"

REM ---- 5. Freshet bulletin ---------------------------------------------------
if not "%S5%"=="1" goto step6
if "%CLIMATE_FAILED%"=="1" call :say "    Note: temperature plots in the freshet bulletin will use the previous climate data."
call :run_step 5 "Freshet bulletin" "5_Freshet_Bulletin.R" "5_freshet_bulletin.log"

:step6
REM ---- 6. Station status table -----------------------------------------------
if "%S6%"=="1" call :run_step 6 "Station status table" "6_Station_Status.R" "6_station_status.log"

REM ---- 7. SWE maps (through Run_7_SWE_Maps.bat: cleans old files first) ------
if "%S7%"=="1" call :run_step 7 "SWE maps" "Run_7_SWE_Maps.bat" "7_swe_maps.log"

:finish
call :say ""
call :say "============================================================"
if "%STATUS%"=="0" if "%PROBLEMS%"=="0" (
  call :say " ALL STEPS OK  - finished %TIME:~0,8%"
  goto summary_done
)
if "%STATUS%"=="0" (
  call :say " ALL STEPS FINISHED, but some errors were reported - see the lines above"
  call :say " or summary.log in: %RUNLOG%"
) else (
  call :say " FAILED at step %STATUS%  - finished %TIME:~0,8%"
  call :say " Open the logs in: %RUNLOG%"
)
:summary_done
set "SHOWFIG=0"
if "%S2%"=="1" set "SHOWFIG=1"
if "%S3%"=="1" set "SHOWFIG=1"
if "%SHOWFIG%"=="1" call :say " Figures: %USERPROFILE%\Documents\NT_Hydrology\Figures\Monthly_Bulletins\%TODAY%"
call :say "============================================================"
title NWT Waters workflows - done (status %STATUS%)

:end_no_log
if "%AUTO%"=="0" pause
exit /b %STATUS%


REM ==========================================================================
REM  :parse_arg <word>  - turn a name / step number / option into flags
REM ==========================================================================
:parse_arg
set "A=%~1"
if "%A%"=="" exit /b 0
if /i "%A%"=="auto"      (set "AUTO=1" & exit /b 0)
if /i "%A%"=="noclimate" (set "NOCLIMATE=1" & exit /b 0)
if /i "%A%"=="monthly"   (set "S1=1" & set "S2=1" & set "S3=1" & exit /b 0)
if /i "%A%"=="freshet"   (set "S1=1" & set "S5=1" & exit /b 0)
if /i "%A%"=="wl"        (set "S4=1" & exit /b 0)
if /i "%A%"=="status"    (set "S6=1" & exit /b 0)
if /i "%A%"=="swe"       (set "S7=1" & exit /b 0)
if /i not "%A%"=="all" goto parse_num
call :parse_arg monthly
set "S4=1"
set "S7=1"
if "%ALL_FRESHET%"=="1" set "S5=1"
if "%ALL_STATUS%"=="1" set "S6=1"
exit /b 0
:parse_num
for %%s in (1 2 3 4 5 6 7) do if "%A%"=="%%s" (set "S%%s=1" & exit /b 0)
set "BADARG=%BADARG% %A%"
exit /b 0


REM ==========================================================================
REM  :count_steps  - TOTAL = number of steps selected
REM ==========================================================================
:count_steps
set /a TOTAL=S1+S2+S3+S4+S5+S6+S7
exit /b 0


REM ==========================================================================
REM  :add_tag <n>  - append step number n to TAG if it is selected
REM ==========================================================================
:add_tag
call set "V=%%S%~1%%"
if "%V%"=="1" set "TAG=%TAG%%~1"
exit /b 0


REM ==========================================================================
REM  :run_step <number> <name> <script> <log file>
REM ==========================================================================
:run_step
set /a N+=1
set "STEPLOG=%RUNLOG%\%~4"
title NWT Waters - %N%/%TOTAL%: step %~1 %~2 (running)
call :say ""
call :say "[%TIME:~0,8%] %N%/%TOTAL%  Step %~1: %~2 ... running  (live log: %~4)"
if /i "%~x3"==".bat" (
  call "%WF%%~3" auto > "%STEPLOG%" 2>&1
) else (
  "%RSCRIPT%" "%WF%%~3" > "%STEPLOG%" 2>&1
)
set "RC=%ERRORLEVEL%"
call :show_output %~1
if "%RC%"=="0" (
  call :say "[%TIME:~0,8%] %N%/%TOTAL%  Step %~1: %~2 ... OK"
) else (
  call :say "[%TIME:~0,8%] %N%/%TOTAL%  Step %~1: %~2 ... FAILED (exit code %RC%) - see %~4"
  if "%STATUS%"=="0" set "STATUS=%~1"
)
exit /b %RC%


REM ==========================================================================
REM  :show_output <step>  - print the useful lines of a step's log
REM ==========================================================================
:show_output
set "PAT=/i /l /c:error"
if "%~1"=="4" set "PAT=/l /c:"ERROR [""
if "%~1"=="5" set "PAT=/l /c:"ERROR [""
if "%~1"=="7" set "PAT=/l /c:"ERROR [""
findstr %PAT% "%STEPLOG%" > nul
if not errorlevel 1 (
  set "PROBLEMS=1"
  echo     Problems reported in step %~1:
  findstr %PAT% "%STEPLOG%"
  findstr %PAT% "%STEPLOG%" >> "%SUMMARY%"
)
if "%~1"=="5" (
  findstr /l /c:"Report saved:" "%STEPLOG%"
  findstr /l /c:"Report saved:" "%STEPLOG%" >> "%SUMMARY%"
)
if "%~1"=="6" (
  findstr /b /l /c:"Status " /c:"Priority " /c:"No changes" /c:"Saved" /c:"Email sent" "%STEPLOG%"
  findstr /b /l /c:"Status " /c:"Priority " /c:"No changes" /c:"Saved" /c:"Email sent" "%STEPLOG%" >> "%SUMMARY%"
)
if "%~1"=="7" (
  findstr /l /c:"Email sent" /c:"SWE maps done" "%STEPLOG%"
  findstr /l /c:"Email sent" /c:"SWE maps done" "%STEPLOG%" >> "%SUMMARY%"
)
exit /b 0


REM ==========================================================================
REM  :say <text>   - print to the window and to summary.log
REM ==========================================================================
:say
echo(%~1
echo(%~1>> "%SUMMARY%"
exit /b 0

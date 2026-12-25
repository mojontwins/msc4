@echo off
rem compare.bat - Do two builds of msc4 compile the same? (as compare.sh)
rem
rem     tests\compare.bat OLD_MSC4.exe NEW_MSC4.exe [SCRIPT.spt ...]
rem
rem Compiles tests\all\all.spt and the scripts given in every mode, with each
rem of the two, and compares everything they write (but the version, in the
rem log). Lists the runs that worked with OLD and are not the same with NEW.
rem The modes are the same as compare.sh's.

setlocal EnableDelayedExpansion
if "%~2"=="" (
	echo usage: compare.bat OLD_MSC4.exe NEW_MSC4.exe [SCRIPT.spt ...]
	exit /b 1
)
set "OLD=%~f1"
set "NEW=%~f2"
set "HERE=%~dp0"
set "T=%TEMP%\msc4-compare-%RANDOM%"
mkdir "%T%"
set n=0
set bad=0

call :script "%HERE%all\all.spt"
shift
shift
:args
if "%~1"=="" goto :argsdone
call :script "%~f1"
shift
goto :args
:argsdone

echo %n% runs, %bad% different
rmdir /s /q "%T%"
if not "%bad%"=="0" exit /b 1
exit /b 0

rem :script FILE - every mode
:script
call :one "%~1" "v=3 target=zx rooms=60"
call :one "%~1" "v=3 target=cpc rooms=60 jumptable"
call :one "%~1" "v=3 target=zx rooms=60 noindexed fastnpant"
call :one "%~1" "v=3 target=zx rooms=60 banked"
call :one "%~1" "v=3 target=gb rooms=60"
call :one "%~1" "v=3 target=gb rooms=60 jumptable"
call :one "%~1" "v=3 target=c64 rooms=60"
call :one "%~1" "v=3 target=c64 rooms=60 jumptable"
call :one "%~1" "v=3 target=zx81"
call :one "%~1" "v=3_100 output=c rooms=60"
call :one "%~1" "v=3_100 output=c rooms=60 textwidth=18"
call :one "%~1" "v=3_100 output=c rooms=60 textres"
call :one "%~1" "v=3.1 target=zx rooms=60"
call :one "%~1" "v=4.X target=zx rooms=60"
call :one "%~1" "v=4.X target=cpc rooms=60"
call :one "%~1" "v=4.5 target=zx rooms=60"
call :one "%~1" "v=4.6 target=zx rooms=60 texts=texts.h"
call :one "%~1" "v=mk2v1 target=zx rooms=60 texts=texts.h"
call :one "%~1" "v=mk2v1 target=zx rooms=60 texts=texts.h rampage"
call :one "%~1" "v=5.X rooms=60"
exit /b 0

rem :one FILE "ARGUMENTS" - with OLD and with NEW
:one
set /a n=n+1
call :run "%OLD%" "%~1" "%T%\a" "%~2"
set "worked=%ok%"
call :run "%NEW%" "%~1" "%T%\b" "%~2"
set same=1
pushd "%T%\a"
for %%f in (*.*) do (
	fc /b "%%f" "%T%\b\%%f" > nul 2>&1
	if errorlevel 1 set same=0
)
popd
pushd "%T%\b"
for %%f in (*.*) do if not exist "%T%\a\%%f" set same=0
popd
if "%worked%%same%"=="10" (
	set /a bad=bad+1
	echo DIFFERENT: %~1  %~2
)
rmdir /s /q "%T%\a"
rmdir /s /q "%T%\b"
exit /b 0

rem :run MSC4 FILE FOLDER "ARGUMENTS" - ok=1 if it compiled
:run
mkdir "%~3"
copy /y "%~2" "%~3\script.spt" > nul
pushd "%~3"
"%~1" in=script.spt %~4 > full.txt 2>&1
set ok=1
if errorlevel 1 set ok=0
if not exist script.spt.bin if not exist scripts.bin set ok=0
rem (without the first line: the version)
find /v "msc v" < full.txt > log.txt
del full.txt
find "ERROR" < log.txt > nul
if not errorlevel 1 set ok=0
popd
exit /b 0

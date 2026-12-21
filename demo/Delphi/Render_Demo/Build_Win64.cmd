@echo off
rem Build one Render_Demo project with dcc64 (Delphi 13, Win64).
rem
rem Usage:  Build_Win64.cmd _217_PrimitiveLanguage
rem
rem The core library root comes from ZROOT (default X:\), so no machine
rem specific absolute path is baked into this script: change ZROOT and the
rem whole set of demos builds against another copy of the library tree.
rem
rem Output contract, identical to the .dproj files:
rem   ..\Binary\<demo>.exe        the only executable location
rem   ..\Temp\Win64\Release       every intermediate file (cleared after work)
rem
rem The IDE uses the same roots through its global library path; the .dproj
rem carries only relative output directories, never a search path.

setlocal enabledelayedexpansion

set "DEMO=%~1"
if "%DEMO%"=="" (
  echo usage: Build_Win64.cmd ^<demo folder^>
  exit /b 1
)

if "%ZROOT%"=="" set "ZROOT=X:\"
if "%BDS%"=="" set "BDS=%ProgramFiles(x86)%\Embarcadero\Studio\37.0"

set "DCC=%BDS%\bin64\dcc64.exe"
if not exist "%DCC%" set "DCC=%ProgramFiles%\Embarcadero\Studio\37.0\bin64\dcc64.exe"
if not exist "%DCC%" (
  echo dcc64.exe not found. Install Delphi 13 or set BDS to the Studio folder.
  exit /b 1
)

rem Unit roots of the Z library used by the render demos, plus the demo-local
rem Common folder (relative, resolved from the demo directory).
set "LIBS=%ZROOT%;%ZROOT%ObjectData;%ZROOT%Render;%ZROOT%Render\DrawInterfaceInFMX;%ZROOT%Learn;%ZROOT%server;%ZROOT%h264;%ZROOT%h265;%ZROOT%ScriptEngine;..\Common"
set "NS=System;System.Win;Data;Data.Win;Datasnap;Datasnap.Win;Web;Web.Win;Soap;Xml;Xml.Win;Bde;Vcl;Vcl.Imaging;Vcl.Touch;Vcl.Samples;Vcl.Shell;Winapi;FMX"

pushd "%~dp0%DEMO%"
if not exist "%DEMO%.dpr" (
  echo %DEMO%.dpr not found in %CD%
  popd
  exit /b 1
)
if not exist "..\Temp\Win64\Release" mkdir "..\Temp\Win64\Release"

"%DCC%" -B -Q -NS"%NS%" -U"%LIBS%" -I"%ZROOT%;%ZROOT%Render" -U"%BDS%\lib\Win64\release" -E"..\Binary" -NU"..\Temp\Win64\Release" "%DEMO%.dpr"
set "RC=%ERRORLEVEL%"
popd

if not "%RC%"=="0" (
  echo build failed: %DEMO%
  exit /b %RC%
)
echo built: ..\Binary\%DEMO%.exe
exit /b 0

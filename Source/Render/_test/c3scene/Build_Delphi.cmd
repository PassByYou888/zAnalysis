@echo off
rem ---------------------------------------------------------------------------
rem  Build and run the 3D scene manager acceptance tests with Delphi 13.
rem
rem  Every source path below is relative to this directory, so the folder can be
rem  copied together with the X: library tree and still build. Only the compiler
rem  itself is looked up outside: set DCC64 if yours lives elsewhere.
rem ---------------------------------------------------------------------------
setlocal
pushd "%~dp0"

if "%DCC64%"=="" set "DCC64=C:\Program Files (x86)\Embarcadero\Studio\37.0\bin64\dcc64.exe"
if not exist "%DCC64%" (
  echo [build] dcc64 not found. Set DCC64 to the full path of dcc64.exe.
  popd
  exit /b 1
)

if not exist out mkdir out
if not exist dcu mkdir dcu

"%DCC64%" -Q ^
  -NS"System;System.Win;Data;Data.Win;Datasnap;Datasnap.Win;Web;Web.Win;Soap;Xml;Xml.Win;Bde;Vcl;Vcl.Imaging;Vcl.Touch;Vcl.Samples;Vcl.Shell;Winapi;FMX" ^
  -U"..\..;..\..\..;..\..\..\Learn;..\..\..\server;..\..\..\h264;..\..\..\h265;..\..\..\ScriptEngine;..\..\DrawInterfaceInFMX" ^
  -I"..\..\..;..\.." ^
  -E"out" -NU"dcu" ^
  c3scene_test.pas
if errorlevel 1 (
  echo [build] compile failed
  popd
  exit /b 1
)

echo [run] out\c3scene_test.exe
pushd out
c3scene_test.exe
set "RC=%ERRORLEVEL%"
popd
echo [run] exit code %RC%
popd
exit /b %RC%

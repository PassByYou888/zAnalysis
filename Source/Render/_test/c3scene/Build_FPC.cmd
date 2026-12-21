@echo off
rem ---------------------------------------------------------------------------
rem  Build and run the 3D scene manager acceptance tests with FPC 3.2.2.
rem
rem  The units are rebuilt from source, no precompiled cache is needed, which is
rem  also the point: this proves the library itself compiles with FPC, not some
rem  stale .ppu. All paths are relative to this directory; only the compiler is
rem  looked up outside: set FPC if yours lives elsewhere.
rem ---------------------------------------------------------------------------
setlocal
pushd "%~dp0"

if "%FPC%"=="" set "FPC=C:\lazarus\fpc\3.2.2\bin\x86_64-win64\fpc.exe"
if not exist "%FPC%" (
  echo [build] fpc not found. Set FPC to the full path of fpc.exe.
  popd
  exit /b 1
)

if not exist out mkdir out
if not exist fpcunits mkdir fpcunits

"%FPC%" -Mdelphi -O2 -Sh -vw ^
  -Fu..\.. -Fu..\..\.. -Fu..\..\..\Learn -Fu..\..\..\server -Fu..\..\..\h264 ^
  -Fu..\..\..\h265 -Fu..\..\..\ScriptEngine ^
  -Fu..\..\..\Chinese -Fu..\..\..\ContextEngine -Fu..\..\..\LingoFuse\pascal\ZNetV2\source ^
  -FU"fpcunits" -o"out\c3scene_test_fpc.exe" ^
  c3scene_test.pas
if errorlevel 1 (
  echo [build] compile failed
  popd
  exit /b 1
)

echo [run] out\c3scene_test_fpc.exe
pushd out
c3scene_test_fpc.exe
set "RC=%ERRORLEVEL%"
popd
echo [run] exit code %RC%
popd
exit /b %RC%

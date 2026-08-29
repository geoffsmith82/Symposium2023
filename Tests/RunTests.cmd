@echo off
rem Build and run the TestAI suite.
rem   RunTests.cmd         - offline tests only (live API tests self-ignore)
rem   RunTests.cmd live    - also run live API tests (needs keys in the ApiKeyStore)
setlocal

for /d %%D in ("%ProgramFiles(x86)%\Embarcadero\Studio\*") do set "BDSDIR=%%D"
if not defined BDSDIR (
  echo Could not find a RAD Studio installation under "%ProgramFiles(x86)%\Embarcadero\Studio".
  exit /b 1
)
call "%BDSDIR%\bin\rsvars.bat"

pushd "%~dp0"
msbuild TestAI.dproj /t:Build /p:Config=Debug /p:Platform=Win64 /v:minimal
if errorlevel 1 (
  popd
  exit /b 1
)

if /i "%~1"=="live" set RUN_LIVE_API_TESTS=1

Win64\Debug\TestAI.exe --exitbehavior:Continue
set EXITCODE=%ERRORLEVEL%
popd
exit /b %EXITCODE%

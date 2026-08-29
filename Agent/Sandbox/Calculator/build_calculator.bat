@echo off
setlocal

REM Move to script directory (project root)
cd /d "%~dp0"

REM Try common Delphi 11 rsvars paths
set "RSVARS=%ProgramFiles(x86)%\Embarcadero\Studio\22.0\bin\rsvars.bat"
if not exist "%RSVARS%" set "RSVARS=%ProgramFiles%\Embarcadero\Studio\22.0\bin\rsvars.bat"

if not exist "%RSVARS%" (
  echo ERROR: rsvars.bat not found.
  echo Please edit this file and set the correct path to rsvars.bat.
  exit /b 1
)

echo Calling: "%RSVARS%"
call "%RSVARS%"
if errorlevel 1 (
  echo ERROR: rsvars.bat failed.
  exit /b 1
)

echo Building Calculator.dproj...
msbuild Calculator.dproj /t:Rebuild /p:Config=Release /p:Platform=Win64 /v:minimal
if errorlevel 1 (
  echo ERROR: Build failed.
  exit /b 1
)

echo.
echo Build finished successfully.
echo Expected output: bin\Win64\Release\Calculator.exe
if exist "bin\Win64\Release\Calculator.exe" (
  echo Found: "%cd%\bin\Win64\Release\Calculator.exe"
) else (
  echo WARNING: EXE not found at expected location.
  echo Searching project tree...
  where /r "%cd%" Calculator.exe
)

endlocal
exit /b 0

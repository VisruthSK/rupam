@echo off
setlocal
set "bash=%ProgramFiles%\Git\bin\bash.exe"
if exist "%bash%" goto run
for /f "delims=" %%g in ('where git 2^>nul') do (
  if exist "%%~dpg..\bin\bash.exe" (set "bash=%%~dpg..\bin\bash.exe" & goto run)
  if exist "%%~dpg..\..\bin\bash.exe" (set "bash=%%~dpg..\..\bin\bash.exe" & goto run)
)
echo scripts\dev.cmd: Git for Windows' bash.exe was not found; install Git for Windows 1>&2
exit /b 1
:run
"%bash%" "%~dpn0" %*
exit /b %errorlevel%

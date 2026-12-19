@echo off
setlocal
powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%~dp0Setup\Delphi\Run-Task.ps1" -Task Install %*
set "MyLangsExit=%errorlevel%"
if /I not "%MYLANGS_NO_PAUSE%"=="1" pause
exit /b %MyLangsExit%

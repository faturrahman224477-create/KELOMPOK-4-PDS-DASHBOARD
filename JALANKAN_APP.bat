@echo off
cd /d "%~dp0"
where Rscript >nul 2>nul
if %errorlevel%==0 (
  Rscript run_auto.R
) else (
  "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" run_auto.R
)
pause

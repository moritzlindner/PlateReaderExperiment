@echo off
cd /d "%~dp0"
where py >nul 2>nul
if not errorlevel 1 (
    set "PYTHON=py -3"
) else (
    set "PYTHON=python"
)
%PYTHON% -m pip install pyinstaller
if errorlevel 1 goto failed
%PYTHON% -m PyInstaller --noconfirm --clean --onefile --windowed --name TecanExperimentBrowser tecan_browser.py
if errorlevel 1 goto failed
echo.
echo Created: %CD%\dist\TecanExperimentBrowser.exe
exit /b 0
:failed
echo Windows executable build failed.
pause
exit /b 1

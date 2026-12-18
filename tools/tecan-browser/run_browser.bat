@echo off
cd /d "%~dp0"
where py >nul 2>nul
if not errorlevel 1 (
    py -3 tecan_browser.py %*
) else (
    python tecan_browser.py %*
)
if errorlevel 1 (
    echo.
    echo Python 3.10+ with Tk is required. Install Python and try again.
    pause
)

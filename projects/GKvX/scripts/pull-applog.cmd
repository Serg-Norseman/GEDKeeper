@echo off
rem Pulls the GEDKeeperX application log from a connected emulator/device to the host.
rem The app writes its log into the private data folder; it is accessible via
rem "run-as" only for DEBUG builds deployed from the IDE.
rem
rem Usage:
rem   pull-applog.cmd          - pull the application log (GEDKeeper2.log)
rem   pull-applog.cmd logcat   - additionally dump the device logcat buffer
setlocal

set PKG=com.SVZsoft.GEDKeeperX
set LOGFILE=GEDKeeper2.log

set "ADB="
if exist "%LOCALAPPDATA%\Android\Sdk\platform-tools\adb.exe" set "ADB=%LOCALAPPDATA%\Android\Sdk\platform-tools\adb.exe"
if not defined ADB if exist "%ProgramFiles(x86)%\Android\android-sdk\platform-tools\adb.exe" set "ADB=%ProgramFiles(x86)%\Android\android-sdk\platform-tools\adb.exe"
if not defined ADB if exist "%ANDROID_HOME%\platform-tools\adb.exe" set "ADB=%ANDROID_HOME%\platform-tools\adb.exe"
if not defined ADB set "ADB=adb"

"%ADB%" devices 2>nul | findstr /r /c:"device$" >nul
if errorlevel 1 (
    echo No adb or no connected device ^(adb: "%ADB%"^).
    echo Add platform-tools to PATH or connect an emulator.
    exit /b 1
)

set "LOGPATH="
for /f "usebackq delims=" %%F in (`"%ADB%" exec-out run-as %PKG% find . -name %LOGFILE% 2^>nul`) do set "LOGPATH=%%F"

if not defined LOGPATH (
    echo %LOGFILE% not found in %PKG% data.
    echo The app must be installed as a DEBUG build and run at least once.
    if /i "%~1"=="logcat" goto logcat
    exit /b 2
)

echo Log file on device: %LOGPATH%
"%ADB%" exec-out run-as %PKG% cat "%LOGPATH%" > "%~dp0%LOGFILE%"
echo Saved to: %~dp0%LOGFILE%

if /i "%~1"=="logcat" goto logcat
exit /b 0

:logcat
echo Dumping device logcat buffer...
"%ADB%" logcat -d > "%~dp0logcat-device.log"
echo Saved to: %~dp0logcat-device.log
exit /b 0

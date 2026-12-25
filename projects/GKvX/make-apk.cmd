@echo off
setlocal

rem Builds a standalone (installable) GEDKeeperX APK with embedded assemblies.
rem Usage: make-apk.cmd [rid] [config]
rem   rid    - android-x64 (default, x64 emulator) or android-arm64 (real devices)
rem   config - Debug (default) or Release
rem Requires Visual Studio 2019/2022/2026 with the MAUI Android workload.
rem dotnet CLI cannot resolve the Android workload bindings on some machines
rem (see GKvX/AGENTS.md), so Visual Studio MSBuild.exe is used explicitly.
rem Output: GEDKeeperX\bin\<config>\net9.0-android\<rid>\*-Signed.apk

set RID=%~1
if "%RID%"=="" set RID=android-x64
set CFG=%~2
if "%CFG%"=="" set CFG=Debug

set "VSWHERE=%ProgramFiles(x86)%\Microsoft Visual Studio\Installer\vswhere.exe"
if not exist "%VSWHERE%" (
    echo ERROR: vswhere.exe not found. Install Visual Studio 2019 or newer.
    exit /b 1
)

rem Prefer VS 2022 (proven for GKvX); fall back to the latest VS with MSBuild.
rem NB: not using "for /f in ('command')" here - the (x86) in the vswhere path
rem breaks the cmd parser inside the in() clause.
set "MSBUILD="
set "GKX_TMP=%TEMP%\gkx-msbuild.txt"
"%VSWHERE%" -latest -version "[17.0,18.0)" -products * -requires Microsoft.Component.MSBuild -find MSBuild/**/Bin/MSBuild.exe > "%GKX_TMP%" 2>nul
set /p MSBUILD=<"%GKX_TMP%"
if "%MSBUILD%"=="" (
    "%VSWHERE%" -latest -products * -requires Microsoft.Component.MSBuild -find MSBuild/**/Bin/MSBuild.exe > "%GKX_TMP%" 2>nul
    set /p MSBUILD=<"%GKX_TMP%"
)
if "%MSBUILD%"=="" (
    echo ERROR: MSBuild.exe not found via vswhere.
    exit /b 1
)
if not defined MSBUILD (
    echo ERROR: MSBuild.exe not found via vswhere.
    exit /b 1
)

echo MSBuild: %MSBUILD%
echo RID: %RID%   Config: %CFG%
echo.

"%MSBUILD%" "%~dp0GEDKeeperX\GEDKeeperX.csproj" -restore ^
    -p:RestoreForce=true -p:Configuration=%CFG% -p:CheckEolWorkloads=false ^
    -p:EmbedAssembliesIntoApk=true -p:RuntimeIdentifier=%RID% ^
    -v:m -nologo
if errorlevel 1 (
    echo BUILD FAILED.
    exit /b 1
)

echo.
echo APK: %~dp0GEDKeeperX\bin\%CFG%\net9.0-android\%RID%\com.SVZsoft.GEDKeeperX-Signed.apk
endlocal

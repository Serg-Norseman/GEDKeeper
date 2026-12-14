@echo off
cls

rem Usage: gk_win_portable.cmd <win86|win64> [version]
rem The version is read from GKData.cs when omitted (win86 -> GKv2, win64 -> GKv3).
set GKARCH=%~1
set GKVER=%~2
set "REPO=%~dp0.."

if "%GKARCH%"=="" set GKARCH=win64

if defined GKVER goto ver_done
if /i "%GKARCH%"=="win86" (set VERSYM=APP_VERSION_2X) else (set VERSYM=APP_VERSION_3X)
set RAWVER=
for /f "tokens=5 delims==;	 " %%a in ('findstr /C:"%VERSYM% = " "%REPO%\projects\GKCore\GKCore\GKData.cs"') do set RAWVER=%%a
set RAWVER=%RAWVER:"=%
for /f "tokens=1-3 delims=." %%a in ("%RAWVER%") do set GKVER=%%a.%%b.%%c
:ver_done

if not exist "%REPO%\bin" (
    echo ERROR: repository output folder not found: %REPO%\bin
    exit /b 1
)

set "SEVENZIP=C:\Program Files\7-zip\7z.exe"
if not exist "%SEVENZIP%" (
    echo ERROR: 7-Zip is not installed: "%SEVENZIP%"
    exit /b 1
)

set lstfile=.\listfile.txt
set zip_fn=.\gedkeeper_%GKVER%_%GKARCH%_portable.zip

echo Processing portable installation start (GEDKeeper %GKVER% %GKARCH%)

del .\*.zip /q

rem Clean the application data and build outputs for a clean portable image
del ..\appdata\*.* /q
for /d %%p in (..\appdata\*) do rd "%%p" /s /q
for /d %%p in (..\bin\*) do rd "%%p" /s /q
rem Strip non-Windows native runtimes from the plugins folder; keep win-x64/win
rem (plugin natives: SQLite, Skia, Lua, ONNX, Magick) and the legacy x64/x86
rem Tesseract folders - the plugins need them at runtime
for /d %%p in ("..\plugins\runtimes\*") do (
    if /i not "%%~nxp"=="win-x64" if /i not "%%~nxp"=="win" rd "%%p" /s /q
)

echo "..\LICENSE" >> %lstfile%
echo ".\make_desktop_link.bat" >> %lstfile%

echo "..\bin\" >> %lstfile%
echo "..\plugins\" >> %lstfile%

echo "..\appdata\" >> %lstfile%
echo "..\backgrounds\" >> %lstfile%
echo "..\externals\" >> %lstfile%
echo "..\locales\" >> %lstfile%
echo "..\samples\" >> %lstfile%
echo "..\scripts\" >> %lstfile%
echo "..\themes\" >> %lstfile%

"%SEVENZIP%" a -tzip -mx=9 -scsWIN %zip_fn% @%lstfile%
del %lstfile%

echo Processing portable installation complete: %zip_fn%

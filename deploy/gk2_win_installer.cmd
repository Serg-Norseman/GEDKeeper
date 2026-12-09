@echo off
cls

rem GKVER is read from GKData.cs (the single source of truth); %1 overrides it
set "REPO=%~dp0.."
set GKVER=%~1
if defined GKVER goto ver_done
set RAWVER=
for /f "tokens=5 delims==;	 " %%a in ('findstr /C:"APP_VERSION_2X = " "%REPO%\projects\GKCore\GKCore\GKData.cs"') do set RAWVER=%%a
set RAWVER=%RAWVER:"=%
for /f "tokens=1-3 delims=." %%a in ("%RAWVER%") do set GKVER=%%a.%%b.%%c
:ver_done

del .\*.exe /q
del .\*.zip /q

"C:\Program Files (x86)\NSIS\makensis.exe" /DAPP_VER=%GKVER% .\gk2_win_setup.nsi
"c:\Program Files\7-zip\7z.exe" a -tzip -mx=9 -scsWIN .\gedkeeper_%GKVER%_win86.zip .\gedkeeper_%GKVER%_win86.exe

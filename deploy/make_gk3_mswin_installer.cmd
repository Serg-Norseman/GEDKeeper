@echo off

call ..\clean.cmd

dotnet build ../projects/GKv3/GEDKeeper3.sln /p:Configuration=Release /p:Platform=MSWin64

set BUILD_STATUS=%ERRORLEVEL%
if %BUILD_STATUS%==0 goto installer
if not %BUILD_STATUS%==0 goto fail

:fail
pause 
exit /b %BUILD_STATUS% 

:installer
rem Strip non-Windows native runtimes from the plugins build output; the
rem installer packs this folder recursively (~0.5 GB of foreign platforms)
for /d %%D in ("..\plugins\runtimes\*") do (
    if /i not "%%~nxD"=="win-x64" if /i not "%%~nxD"=="win" rd "%%D" /s /q
)
rem cd .\deploy
call gk3_win_installer.cmd
rem cd ..
pause
exit /b 0

@echo off

call ..\clean.cmd

set MSBDIR="C:\Program Files\Microsoft Visual Studio\2022\Community\MSBuild\Current\Bin"
@if exist %MSBDIR%\msbuild.exe goto build

set MSBDIR="C:\Program Files (x86)\Microsoft Visual Studio\2019\Community\MSBuild\Current\Bin"
@if exist %MSBDIR%\msbuild.exe goto build

set MSBDIR="C:\Program Files (x86)\Microsoft Visual Studio\2017\BuildTools\MSBuild\15.0\Bin"
@if exist %MSBDIR%\msbuild.exe goto build

echo Build is not possible!
goto quit

:build
rem clean.cmd wipes obj\, so a NuGet restore is required before the build;
rem RestorePackagesConfig is needed for the classic GKv2 projects (their obj
rem folders are shared with the net8 *.nstd.csproj variants used by GKv3)
%MSBDIR%\msbuild.exe ..\projects\GKv2\GEDKeeper2.sln /t:Restore /p:RestorePackagesConfig=true /v:quiet
rem The classic projects keep their obj\ folder shared with the *.nstd.csproj
rem variants; their left-over project.assets.json (netstandard2.0) breaks the
rem legacy NuGet asset resolution for .NETFramework v4.8. The classic projects
rem reference their libraries by HintPath, so NuGet asset resolution is
rem disabled for this build via a non-existing ProjectLockFile.
%MSBDIR%\msbuild.exe ..\projects\GKv2\GEDKeeper2.sln /p:Configuration=Release /p:Platform="x86" /t:Rebuild /p:ProjectLockFile=disabled.assets.json /v:quiet

set BUILD_STATUS=%ERRORLEVEL%
if %BUILD_STATUS%==0 goto installer
if not %BUILD_STATUS%==0 goto fail

:fail
pause 
exit /b %BUILD_STATUS% 

:installer
rem cd .\deploy
call gk_win_portable.cmd win86
rem cd ..
pause
exit /b 0

:quit

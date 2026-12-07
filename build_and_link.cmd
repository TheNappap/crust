@echo off
setlocal

if not defined VSCMD_VER (
    call :setup_msvc
    if errorlevel 1 exit /b 1
)
if /I not "%VSCMD_ARG_TGT_ARCH%"=="x64" (
    echo Error: This script requires an x64 Visual Studio developer environment. 1>&2
    exit /b 1
)

call cargo run --manifest-path "%~dp0Cargo.toml" -- "%~dp0test.cr"
if errorlevel 1 exit /b 1
link /OUT:main.exe main.o main_print.lib kernel32.lib ntdll.lib userenv.lib ws2_32.lib dbghelp.lib /defaultlib:msvcrt
exit /b %errorlevel%

:setup_msvc
set "VSWHERE=%ProgramFiles(x86)%\Microsoft Visual Studio\Installer\vswhere.exe"
if not exist "%VSWHERE%" (
    echo Error: Visual Studio Installer not found. Install the C++ Build Tools and Windows SDK. 1>&2
    exit /b 1
)
for /f "usebackq delims=" %%I in (`"%VSWHERE%" -latest -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -find VC\Auxiliary\Build\vcvarsall.bat`) do set "VCVARS=%%I"
if not defined VCVARS (
    echo Error: Visual Studio C++ Build Tools not found. 1>&2
    exit /b 1
)
call "%VCVARS%" x64 >nul
if errorlevel 1 (
    echo Error: Failed to initialize the Visual Studio build environment. 1>&2
    exit /b 1
)
exit /b 0
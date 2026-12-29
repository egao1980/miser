@echo off
rem build.bat -- Build the Miser VM and its tests on Windows.
rem
rem   build.bat [msvc^|clang-cl] [static^|ucrt] [test^|bench^|release-world^|release^|ansi-test] [ANSI prefixes...]
rem   build.bat [msvc^|clang-cl] [static^|ucrt] subset NAME-OR-FILE [--strip]
rem
rem build\miser-vm.exe is the bare VM; release-world also builds the release
rem world, build\miser.mir, and release the miser executable, build\miser.exe,
rem the bare VM with the release world in it. Set JIT=0 to omit SLJIT.
rem
rem Run from a Visual Studio developer command prompt, or let this
rem script find vcvars64.bat with vswhere.

setlocal enabledelayedexpansion
set TOOL=%1
if "%TOOL%"=="" set TOOL=msvc

if defined VSCMD_ARG_TGT_ARCH (
  set ARCH=%VSCMD_ARG_TGT_ARCH%
  if /i "!ARCH!"=="amd64" set ARCH=x64
) else if /i "%PROCESSOR_ARCHITECTURE%"=="ARM64" (
  set ARCH=arm64
) else (
  set ARCH=x64
)

where cl >nul 2>nul
if errorlevel 1 (
  for /f "usebackq delims=" %%i in (`"%ProgramFiles(x86)%\Microsoft Visual Studio\Installer\vswhere.exe" -latest -products * -property installationPath`) do set VSDIR=%%i
  if "!VSDIR!"=="" (
    echo build.bat: cannot find Visual Studio
    exit /b 1
  )
  if /i "!ARCH!"=="arm64" (
    call "!VSDIR!\VC\Auxiliary\Build\vcvarsarm64.bat" >nul
  ) else if /i "!ARCH!"=="x86" (
    call "!VSDIR!\VC\Auxiliary\Build\vcvars32.bat" >nul
  ) else (
    call "!VSDIR!\VC\Auxiliary\Build\vcvars64.bat" >nul
  )
)

set CFLAGS=/nologo /std:c11 /O2 /MT
if /i "%TOOL%"=="msvc" (
  set CC=cl
  set FLAGS=%CFLAGS% /experimental:c11atomics /W4 /WX
) else if /i "%TOOL%"=="clang-cl" (
  set CC=clang-cl
  set FLAGS=%CFLAGS% /W4 /WX /clang:-pedantic-errors
) else (
  echo build.bat: unknown toolchain %TOOL%
  exit /b 1
)
rem Most programs use no sockets, so ws2_32.dll is not loaded at every start:
rem /DELAYLOAD below keeps the VM's own calls from loading it before the
rem socket module does, which also starts Winsock (src\sockets\sockets.lisp).
rem Apart from it the VM imports only kernel32.dll and the C runtime. The
rem test program also links shell32.dll, to compare the VM's arguments with
rem its own.
set LIBS=ws2_32.lib delayimp.lib
set TEST_LIBS=shell32.lib
rem Link static libffi when available (or required via FFI=1); pass FFI=0 to use
rem the built-in fixed signature table without libffi.
set FFI_ROOT=
set FFI_LIB=
if not "%FFI%"=="0" (
  if defined LIBFFI_DIR (
    if exist "%LIBFFI_DIR%\include\ffi.h" set "FFI_ROOT=%LIBFFI_DIR%"
  )
  if not defined FFI_ROOT if defined VCPKG_INSTALLATION_ROOT (
    if exist "%VCPKG_INSTALLATION_ROOT%\installed\!ARCH!-windows-static\include\ffi.h" (
      set "FFI_ROOT=%VCPKG_INSTALLATION_ROOT%\installed\!ARCH!-windows-static"
    )
  )
  if not defined FFI_ROOT (
    if exist "build\libffi\include\ffi.h" set "FFI_ROOT=build\libffi"
  )
  if defined FFI_ROOT (
    if exist "!FFI_ROOT!\lib\libffi.lib" (
      set "FFI_LIB=!FFI_ROOT!\lib\libffi.lib"
    ) else if exist "!FFI_ROOT!\lib\ffi.lib" (
      set "FFI_LIB=!FFI_ROOT!\lib\ffi.lib"
    )
  )
)
if defined FFI_LIB (
  set FLAGS=!FLAGS! /DFFI_STATIC_BUILD
  if /i "%TOOL%"=="msvc" (
    set FLAGS=!FLAGS! /external:I"!FFI_ROOT!\include" /external:W0
  ) else (
    set FLAGS=!FLAGS! /imsvc"!FFI_ROOT!\include"
  )
  set LIBS=!LIBS! "!FFI_LIB!"
) else if "%FFI%"=="1" (
  echo build.bat: FFI=1 requested, but static libffi was not found ^(set LIBFFI_DIR or run vcpkg install libffi:!ARCH!-windows-static^)
  exit /b 1
) else (
  set FLAGS=!FLAGS! /DMISER_NO_FFI
)
rem The version that the build gives Miser: the environment variable
rem MISER_VERSION, as in set MISER_VERSION=0.1.0, which the world's build
rem reads too, or else dev, a development build.
if defined MISER_VERSION set FLAGS=!FLAGS! /DMISER_VERSION=\"!MISER_VERSION!\"
rem A saved executable embeds this VM; do not stamp it with the link time.
rem Reserve an 8 MB C stack to match POSIX defaults for deep FFI callbacks.
set LINKFLAGS=/link /Brepro /STACK:8388608 /DELAYLOAD:ws2_32.dll
rem Keep the compiler support library static in both builds. /MD would
rem also import VCRUNTIME140.dll, which isn't supplied by Windows.
if /i "%~2"=="ucrt" (
  set LINKFLAGS=!LINKFLAGS! /NODEFAULTLIB:libucrt.lib ucrt.lib
  shift /2
) else if /i "%~2"=="static" (
  shift /2
)
rem Don't silently build a static VM for a misspelled linkage option.
if not "%~2"=="" (
  for %%t in (test bench release-world release ansi-test subset) do if /i "%~2"=="%%t" goto build
  echo build.bat: unknown runtime or target "%~2" 1>&2
  exit /b 1
)

:build
if not exist build mkdir build

set VM_SRC=
set LIB_SRC=
for %%f in (src\vm\*.c) do (
  set VM_SRC=!VM_SRC! %%f
  if /i not "%%~nxf"=="main.c" set LIB_SRC=!LIB_SRC! %%f
)
set TEST_SRC=
for %%f in (tests\vm\*.c) do set TEST_SRC=!TEST_SRC! %%f

if not defined JIT (
  set JIT=0
  if /i "%ARCH%"=="x64" set JIT=1
  if /i "%ARCH%"=="arm64" set JIT=1
)
if "%JIT%"=="1" (
  call :sljit || exit /b 1
) else if not "%JIT%"=="0" (
  echo build.bat: JIT must be 0 or 1 1>&2
  exit /b 1
)

%CC% %FLAGS% /Fobuild\ /Fe:build\miser-vm.exe %VM_SRC% %LIBS% %LINKFLAGS% || exit /b 1

if /i "%2"=="subset" (
  sbcl --script tools\build-world.lisp --implementation-subset %3 %4 %5 %6 %7 %8 %9
  exit /b !errorlevel!
)
if /i "%2"=="ansi-test" (
  sbcl --script tools\ansi-test.lisp %3 %4 %5 %6 %7 %8 %9
  exit /b !errorlevel!
)
if /i "%2"=="test" (
  %CC% %FLAGS% /Fobuild\ /Fe:build\miser-test.exe %LIB_SRC% %TEST_SRC% %LIBS% %TEST_LIBS% %LINKFLAGS% || exit /b 1
  build\miser-vm.exe --version || exit /b 1
  build\miser-test.exe || exit /b 1
)
if /i "%2"=="bench" (
  %CC% %FLAGS% /Fobuild\ /Fe:build\miser-test.exe %LIB_SRC% %TEST_SRC% %LIBS% %TEST_LIBS% %LINKFLAGS% || exit /b 1
  build\miser-test.exe bench || exit /b 1
)
set WORLD=
if /i "%2"=="release-world" set WORLD=1
if /i "%2"=="release" set WORLD=1
if "%WORLD%"=="1" (
  sbcl --script tools\build-world.lisp --release || exit /b 1
  build\miser-vm.exe build\cold.mir || exit /b 1
)
if /i "%2"=="release" (
  build\miser-vm.exe build\miser.mir tools\build-executable.lisp build\miser.exe build\miser.mir build\miser-vm.exe || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-gray.tape src\ext\miser-gray.lisp src\gray\streams.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-thread.tape src\ext\miser-thread.lisp src\threads\threads.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-fiber.tape src\ext\miser-fiber.lisp src\threads\fibers.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-concurrency.tape src\ext\miser-concurrency.lisp src\concurrency\mailbox.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-ffi.tape src\ext\miser-ffi.lisp src\ext\ffi.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-socket.tape src\ext\miser-socket.lisp src\sockets\conditions.lisp src\sockets\addresses.lisp src\sockets\sockets.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-term.tape src\ext\miser-term.lisp src\term\term.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-prof.tape modules\miser-prof.lisp || exit /b 1
  build\miser-vm.exe build\miser.mir tools\build-module.lisp build\modules\miser-deflate.tape modules\miser-deflate.lisp || exit /b 1
  copy /y modules\miser-*.asd build\modules\ >nul || exit /b 1
)
exit /b 0

:sljit
if /i not "%ARCH%"=="x64" if /i not "%ARCH%"=="arm64" (
  echo build.bat: the JIT requires x64 or ARM64 1>&2
  exit /b 1
)
for /f "eol=# delims=" %%v in (tools\sljit.mk) do set "%%v"
if not defined SLJIT_DIR (
  set "SLJIT_DIR=build\sljit-%SLJIT_REV%"
  if not exist "!SLJIT_DIR!\sljit_src\sljitLir.c" (
    curl.exe -fsSL --retry 3 -o build\sljit.tar.gz https://codeload.github.com/zherczeg/sljit/tar.gz/%SLJIT_REV% || exit /b 1
    powershell.exe -NoProfile -NonInteractive -Command "if ((Get-FileHash -LiteralPath 'build\sljit.tar.gz' -Algorithm SHA256).Hash -ne $env:SLJIT_SHA256) { throw 'SLJIT checksum mismatch' }" || exit /b 1
    tar.exe -xzf build\sljit.tar.gz -C build sljit-%SLJIT_REV%/sljit_src sljit-%SLJIT_REV%/LICENSE || exit /b 1
  )
)
set "SRC=%SLJIT_DIR%\sljit_src"
set SLJIT_FLAGS=%SLJIT_FLAGS% -DSLJIT_WX_EXECUTABLE_ALLOCATOR=1
%CC% %CFLAGS% %SLJIT_FLAGS% /c /Fobuild\sljit.obj "%SRC%\sljitLir.c" || exit /b 1
set FLAGS=%FLAGS% /DMISER_JIT %SLJIT_FLAGS%
if /i "%TOOL%"=="msvc" (
  set FLAGS=!FLAGS! /external:I"%SRC%" /external:W0
) else (
  set FLAGS=!FLAGS! /imsvc"%SRC%"
)
set LIBS=build\sljit.obj %LIBS%
exit /b 0

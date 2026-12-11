@echo off
setlocal
pushd "%~dp0"

if not exist "..\bin\oz3asm.exe" set "missing=oz3asm.exe" & goto :missing
if not exist "..\bin\oz3dsk.exe" set "missing=oz3dsk.exe" & goto :missing

if not exist "files" mkdir "files"
if not exist "disks" mkdir "disks"

..\bin\oz3asm --bare ..\oz3\ozzy\machine\loader.oza files\loader.sys
..\bin\oz3dsk disks/system.ozd new 720K
..\bin\oz3dsk disks/system.ozd format --label SYSTEM
..\bin\oz3dsk disks/system.ozd boot files/loader.sys
goto :end

:missing
echo ERROR: required file not found: %missing%

:end
popd

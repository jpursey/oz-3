@echo off
setlocal
pushd "%~dp0"

if not exist "..\bin\oz3asm.exe" set "missing=oz3asm.exe" & goto :missing
if not exist "..\bin\oz3dsk.exe" set "missing=oz3dsk.exe" & goto :missing

if not exist "files" mkdir "files"
if not exist "disks\system.ozd" mkdir "disks\system.ozd"

..\bin\oz3asm.exe ..\oz3\ozzy\ozos\ozos.oza ..\out\ozos.sys --bare --map
..\bin\oz3dsk.exe disks/system.ozd put ..\out\ozos.sys
..\bin\oz3dsk.exe disks/system.ozd put ..\out\ozos.oz3m
..\bin\oz3dsk.exe disks/system.ozd put ..\oz3\ozzy\ozos\ozos.oza
..\bin\oz3dsk.exe disks/system.ozd put ..\oz3\ozzy\ozos\constants.oza
..\bin\oz3dsk.exe disks/system.ozd put ..\oz3\ozzy\ozos\machine.oza
..\bin\oz3dsk.exe disks/system.ozd put ..\oz3\ozzy\ozos\macros.oza

goto :end

:missing
echo ERROR: required file not found: %missing%

:end
popd

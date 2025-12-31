@echo off
echo Pokretanje N-Body simulacije...
if exist nbody.exe (
    nbody.exe
) else (
    echo nbody.exe ne postoji. Pokrenite prvo build.bat
    pause
)


@echo off
echo Kompajliranje N-Body simulacije...
ghc --make -o nbody.exe nbody.hs
if %errorlevel% == 0 (
    echo.
    echo Kompajliranje uspesno! Pokrenite nbody.exe
) else (
    echo.
    echo Greska pri kompajliranju. Proverite da li je GHC instaliran i u PATH-u.
    echo Takodje proverite da li je gloss biblioteka instalirana: cabal install gloss
)
pause


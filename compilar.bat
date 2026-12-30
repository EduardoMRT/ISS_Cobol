@echo off
rem Compila os tres programas em bin\ (Windows, com o cobc no PATH).
cd /d "%~dp0"
if not exist bin mkdir bin
if not exist saida mkdir saida
cobc -x -Wall -I copybooks -o bin\isscarga.exe src\ISSCARGA.cbl || exit /b 1
cobc -x -Wall -I copybooks -o bin\issproc.exe src\ISSPROC.cbl src\ISSCALC.cbl || exit /b 1
cobc -x -Wall -I copybooks -o bin\isstela.exe src\ISSTELA.cbl || exit /b 1
echo Compilado em bin\

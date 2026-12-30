#!/bin/sh
# Compila os três programas em bin/ (Linux, macOS ou WSL).
#   -x            gera executável
#   -Wall         mostra todos os avisos
#   -I copybooks  onde procurar os arquivos do COPY
set -e
cd "$(dirname "$0")"
mkdir -p bin saida
cobc -x -Wall -I copybooks -o bin/isscarga src/ISSCARGA.cbl
cobc -x -Wall -I copybooks -o bin/issproc  src/ISSPROC.cbl src/ISSCALC.cbl
cobc -x -Wall -I copybooks -o bin/isstela  src/ISSTELA.cbl
echo "Compilado em bin/"

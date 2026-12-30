#!/bin/sh
# Testa o cálculo e compara o lote de exemplo com o resultado esperado.
# ATENÇÃO: recria dados/contribuintes.dat a partir do .txt.
cd "$(dirname "$0")" || exit 1
./compilar.sh || exit 1
falhas=0

cobc -x -Wall -I copybooks -o bin/tstcalc tests/TSTCALC.cbl src/ISSCALC.cbl || exit 1
bin/tstcalc || falhas=1

bin/isscarga > /dev/null || falhas=1
bin/issproc 202612 > /dev/null
[ $? -eq 4 ] || { echo "FALHA codigo de retorno do issproc"; falhas=1; }

# A data de emissão muda todo dia, então é mascarada.
sed 's/EMISSAO: ........../EMISSAO: XX\/XX\/XXXX/' saida/relatorio.txt > saida/relatorio-teste.txt
for arq in relatorio-teste rejeitos; do
    if diff "tests/esperado/$arq.txt" "saida/$arq.txt"; then
        echo "OK    $arq"
    else
        echo "FALHA $arq"; falhas=1
    fi
done
exit $falhas

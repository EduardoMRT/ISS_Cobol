# ISS_Cobol

Processamento mensal de ISS em COBOL, feito para estudo. Lê um arquivo de notas, valida, calcula o imposto e gera um relatório com total por contribuinte. Também tem uma tela de cadastro.

Os dados são fictícios e as regras foram simplificadas: não use para apurar imposto de verdade.

## Como rodar

Precisa do [GnuCOBOL](https://gnucobol.sourceforge.io/) 3.x com suporte a arquivo indexado e a tela. No Ubuntu/Debian: `sudo apt install gnucobol3`. Para conferir: `cobc --info`.

```sh
./compilar.sh           # no Windows: compilar.bat
bin/isscarga            # 1. cria o cadastro indexado
bin/issproc 202612      # 2. processa a competência AAAAMM
bin/isstela             # tela de cadastro
```

Rode sempre a partir da raiz do projeto, porque os caminhos dos arquivos são relativos.

O resultado sai em `saida/relatorio.txt` e `saida/rejeitos.txt`. Com os dados de exemplo, o `issproc` termina com código **4**: é o esperado, significa "terminou, mas houve rejeitos".

`./testar.sh` testa o cálculo e compara o lote de exemplo com `tests/esperado/`. Ele recria o cadastro a partir do `.txt`, descartando o que foi alterado pela tela.

## Ordem de leitura sugerida

| # | Arquivo | O que aprender |
|---|---|---|
| 1 | `src/ISSCARGA.cbl` | Divisões, colunas, arquivos, `PERFORM`, `FILE STATUS` |
| 2 | `copybooks/NOTA.cpy` | `PICTURE`, níveis, `REDEFINES`, nível 88 |
| 3 | `src/ISSCALC.cbl` | Subprograma, `LINKAGE SECTION`, `COMPUTE ROUNDED` |
| 4 | `src/ISSPROC.cbl` | `SORT`, `EVALUATE`, quebra de controle, relatório |
| 5 | `src/ISSTELA.cbl` | `SCREEN SECTION`, `REWRITE`, `DELETE`, `START` |

## Regras implementadas

- Base = valor do serviço − deduções. ISS = base × alíquota, arredondado para centavos.
- ISS retido pelo tomador aparece no relatório, mas não entra no valor a recolher.
- Nota cancelada é contada e ignorada.
- Vai para rejeitos: campo não numérico, indicador inválido, nota duplicada, contribuinte não cadastrado ou inativo, data inexistente, outra competência, valor zerado, dedução maior que o valor e alíquota fora de 2% a 5%.

## Layout de `dados/notas.txt`

| Colunas | Campo | Formato |
|---|---|---|
| 1-8 | Inscrição municipal | 8 dígitos |
| 9-16 | Número da nota | 8 dígitos |
| 17-24 | Data de emissão | AAAAMMDD |
| 25-29 | Código do serviço | texto, ex.: `01.07` |
| 30-40 | Valor do serviço | 11 dígitos, 2 decimais sem vírgula |
| 41-51 | Deduções | 11 dígitos, 2 decimais sem vírgula |
| 52-55 | Alíquota (%) | 4 dígitos, 2 decimais sem vírgula |
| 56 | ISS retido | `S` ou `N` |
| 57 | Situação | `N` normal, `C` cancelada |

## Exercícios

1. Mostrar no relatório a quantidade de notas canceladas de cada contribuinte.
2. Criar um subprograma que valide os dígitos do CNPJ e usá-lo na `ISSTELA`.
3. Adicionar uma segunda quebra: subtotal por código de serviço dentro do contribuinte.
4. Gravar um arquivo de guias, com um registro por contribuinte com ISS a recolher.
5. Trocar o `SORT ... USING/GIVING` por `INPUT PROCEDURE` e validar as notas antes de ordenar.

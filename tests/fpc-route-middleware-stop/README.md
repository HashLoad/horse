# Regressão de interrupção por middleware de rota no FPC

Execute na raiz do repositório, em Linux com FPC e as units FCL instaladas:

```sh
sh tests/fpc-route-middleware-stop/run-route-middleware-stop-test.sh
```

O teste garante que um middleware de rota que não chama `Next` interrompe a cadeia:
os callbacks seguintes e o handler não podem executar, e status e corpo definidos
pelo middleware são preservados.

São 24 casos, 12 para cada roteador (Tree e Radix), em rota estática (`GET`) e com
parâmetro (`DELETE`). Em `chain`, `P` é um middleware que chama `Next` e `D` um que
não chama. O teste exercita os roteadores diretamente; não abre um servidor HTTP.

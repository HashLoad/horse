# Regressão do framing epoll no FPC

Na raiz do repositório, em Linux com FPC/FCL:

```sh
sh tests/fpc-epoll-framing/run-epoll-framing-test.sh
sh tests/fpc-epoll-framing/run-epoll-framing-test.sh -dHORSE_PROVIDER_EPOLL
```

O script recompila o teste **e as units do Horse** (`-B`) com range checking
(`-Cr`) e overflow checking (`-Co`) ativados. O programa recusa compilação sem
essas verificações. `heaptrc` (`-gh`) detecta blocos não liberados; falhas de
compilação, verificações ou memória retornam código diferente de zero.

Os testes chamam as funções de framing do provider epoll
(`FastFindHeaderEndAndContentLength` e `FastIsChunked`) diretamente, com
requisições montadas na mão, sem abrir um servidor HTTP. Cobrem o
GHSA-q998-mg6f-xv5w (CWE-444): `Content-Length` e `Transfer-Encoding`
escondidos na linha da requisição (URL/query) ou dentro do valor de outro
cabeçalho não podem decidir o enquadramento do corpo; valores duplicados
ou malformados de `Content-Length` são rejeitados; e `chunked` só conta
como um token inteiro entre as codificações de transferência.

`HORSE_TEST_SOURCE` pode apontar para um diretório com uma versão anterior da
unit, permitindo reproduzir a falha sem modificar os fontes do checkout.

## Exemplo minimo de sistema web com Yesod
```bash
stack exec --package yesod -- ghc
```
### Executar
```bash
stack Main
```
### Compilar o arquivo Main.hs para executavel
```bash
stack exec -- ghc Main.hs -o primeiroProjeto
```
### Executar o arquivo
```bash
 ./primeiroProjeto
```
### Executar o arquivo
```bash
stack new ExemploScaffold yesod-minimal
```

## Scaffold Yesod
```
stack new ExemploScaffold yesodweb/minimal
stack new ExemploScaffold yesodweb/simple
stack new ExemploScaffold yesodweb/sqlite
stack new ExemploScaffold yesodweb/postgres
stack new ExemploScaffold yesodweb/mysql
stack new ExemploScaffold yesodweb/mongo
```
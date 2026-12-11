# gm_lang

Un piccolo interprete scritto in OCaml per espressioni aritmetiche con
variabili e assegnazioni. Il progetto comprende un lexer, un parser a
discesa ricorsiva, un valutatore con gestione degli errori tramite `result`
e un REPL interattivo.

## Requisiti

- OCaml (con `opam`)
- Dune

## Compilazione ed esecuzione

```sh
dune build
dune exec ./bin/gm_lang.exe
```

## Uso

Il REPL legge una riga alla volta. Sono supportati i numeri interi, gli
operatori `+`, `-`, `*`, `/`, le parentesi e le variabili (nomi che
iniziano con una lettera o con `_`).

```
> x = 5
x = 5
> x * 2 + 1
11
> x = x + 1
x = 6
> y
No variable named y found in evaluation context!
> 8 / (4 - 4)
Divisor evaluated to zero!
```

Per uscire digita `quit` oppure premi Ctrl-D.

## Struttura del progetto

```
bin/gm_lang.ml      punto di ingresso dell'eseguibile
lib/                libreria interpreter_lib
  utils.ml          operatore let* per i result
  ast.ml            espressioni e istruzioni
  primitives.ml     token ed errori di parsing
  lexer.ml          da caratteri a token
  parser.ml         da token a istruzioni
  evaluator.ml      valutazione delle espressioni
  interpreter.ml    collega parsing e valutazione
  messages.ml       conversione degli errori in testo
  repl.ml           ciclo interattivo
```


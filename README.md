
# Static Analyzer for a Small Expression Language

This is a compact Haskell implementation of the CS 252 proposal project.
It parses a small expression language, builds an AST, then runs separate static analysis passes.

## Features

- Undefined variable detection
- Unused variable warnings
- Type checking for integers, booleans, `if`, `let`, lambdas, and application
- Dead-code warnings for `if true ...` or `if false ...`
- Diagnostics include source positions

## Language examples

```txt
let x = 10 in
if x < 20 then x + 1 else x - 1
```

```txt
let f = \x : Int => x + 1 in
f 41
```

```txt
let unused = true in
if false then 1 else 2
```

## Grammar sketch

```txt
expr   ::= let name = expr in expr
         | if expr then expr else expr
         | \ name : type => expr
         | expr + expr | expr - expr | expr < expr | expr == expr
         | expr expr
         | int | true | false | name | (expr)

type   ::= Int | Bool | type -> type | (type)
```

## Run

```bash
cabal update
cabal run static-analyzer -- examples/good.expr
cabal run static-analyzer -- examples/bad.expr
cabal test
```

With Stack, create a normal Stack project and keep the same `src`, `app`, and `test` folders.
=======
# static-analyzer-haskell

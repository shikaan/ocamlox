OCamlox
---

A `lox` implementation from [Crafting Interpreters](https://craftinginterpreters.com/) in OCaml.

## Grammar

```
expression  → comma ;
comma       → equality ( "," equality )*;
equality    → comparison ( ( "!=" | "==" ) comparison )* ;
comparison  → term ( ( ">" | ">=" | "<" | "<=" ) term )* ;
term        → factor ( ( "-" | "+" ) factor )* ;
factor      → unary ( ( "/" | "*" ) unary )* ;
unary       → ( "!" | "-" ) unary | primary ;
primary     → NUMBER | STRING | "true" | "false" | "nil" | "(" expression ")" ;
```

OCamlox
---

A `lox` implementation from [Crafting Interpreters](https://craftinginterpreters.com/) in OCaml.

## Grammar

```
expression  → assignment ;
assignment  → IDENTIFIER "=" assignment | comma ;
comma       → ternary ( "," ternary )*;
ternary     → equality ("?" ternary ":" ternary)?; 
equality    → comparison ( ( "!=" | "==" ) comparison )* ;
comparison  → term ( ( ">" | ">=" | "<" | "<=" ) term )* ;
term        → factor ( ( "-" | "+" ) factor )* ;
factor      → unary ( ( "/" | "*" ) unary )* ;
unary       → ( "!" | "-" ) unary | primary ;
primary     → NUMBER | STRING | "true" | "false" | "nil" | "(" expression ")"
            | IDENTIFIER ;
```

```
program     → declaration* EOF ;
declaration → varDecl | statement ;
statement   → exprStmt | printStmt | block ;
block       → "{" declaration* "}" ;
exprStmt    → expression ";" ;
printStmt   → "print" expression ";" ;
varDecl     → "var" IDENTIFIER ( "=" expression )? ";" ;
```

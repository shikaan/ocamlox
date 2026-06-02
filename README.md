OCamlox
---

A `lox` implementation from [Crafting Interpreters](https://craftinginterpreters.com/) in OCaml.

## Grammar

```
expression  → assignment ;
assignment  → IDENTIFIER "=" assignment | logic_or ;
logic_or    → logic_and ( "or" logic_and )* ;
logic_and   → comma ( "and" comma )* ;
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
statement   → exprStmt | printStmt | ifStmt | block ;
block       → "{" declaration* "}" ;
exprStmt    → expression ";" ;
printStmt   → "print" expression ";" ;
ifStmt      → "if" expression block ("else" block)? ;
forStmt     → "for" ( expression | IDENTIFIER "in" range ) block ;
range       → term ".." term ;
varDecl     → "var" IDENTIFIER ( "=" expression )? ";" ;
```

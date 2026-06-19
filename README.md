OCamlox
---

A `lox` implementation from
[Crafting Interpreters](https://craftinginterpreters.com/) in OCaml.

## Grammar

```
expression  ::=  comma ;
comma       ::=  assignment ( "," assignment )* ;
assignment  ::=  IDENTIFIER "=" assignment | logic_or ;
logic_or    ::=  logic_and ( "or" logic_and )* ;
logic_and   ::=  ternary ( "and" ternary )* ;
ternary     ::=  range ("?" ternary ":" ternary)? ;
range       ::=  equality (".." equality)? ;
equality    ::=  comparison ( ( "!=" | "==" ) comparison )* ;
comparison  ::=  term ( ( ">" | ">=" | "<" | "<=" ) term )* ;
term        ::=  factor ( ( "-" | "+" ) factor )* ;
factor      ::=  unary ( ( "/" | "*" ) unary )* ;
unary       ::=  ( "!" | "-" ) unary | call ;
call        ::=  primary ( "(" arguments? ")" )* ;
arguments   ::=  assignment ("," assignment )* ;
primary     ::=  NUMBER | STRING | "true" | "false" | "nil" | "(" expression ")"
                 | IDENTIFIER ;
```

```
program     ::=  declaration* EOF ;
declaration ::=  fnDecl | varDecl | statement ;
statement   ::=  exprStmt | printStmt | returnsStmt | ifStmt | forStmt | block ;
block       ::=  "{" declaration* "}" ;
exprStmt    ::=  expression ";" ;
printStmt   ::=  "print" expression ";" ;
returnStmt  ::=  "return" expression? ";" ;
ifStmt      ::=  "if" expression block ("else" block)? ;
forStmt     ::=  "for" ( expression | "var" IDENTIFIER "in" range ) block ;
varDecl     ::=  "var" IDENTIFIER ( "=" expression )? ";" ;
fnDecl      ::=  "fn" IDENTIFIER "(" parameters ")" block ; 
parameters  ::=  IDENTIFIER ( "," IDENTIFIER )* ;
```


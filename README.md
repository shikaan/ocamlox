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
unary       ::=  ( "!" | "-" ) unary | postfix ;
postfix     ::=  primary ( call | access | create | update )* ;
  call      ::=  "(" args? ")" ;
  access    ::=  "." IDENTIFIER ;
  create    ::=  record ;
  update    ::=  "with" record ;
  args      ::=  assignment ( "," assignment )* ;
record      ::=  "#{" fields? "}" ;
  field     ::=  IDENTIFIER ":" assignment ;
  fields    ::=  field ( "," field )* ;
primary     ::=  NUMBER | STRING | "true" | "false" | "nil" | "(" expression ")"
                 | IDENTIFIER ;
```

```
program     ::=  declaration* EOF ;
declaration ::=  fnDecl | varDecl | structDecl | statement ;

structDecl  ::=  "struct" IDENTIFIER "{" ( IDENTIFIER ( "," IDENTIFIER )* )? "}" ";" ;

varDecl     ::=  "var" IDENTIFIER ( "=" expression )? ";" ;

fnDecl      ::=  "fn" IDENTIFIER "(" params ")" block ; 
  params    ::=  IDENTIFIER ( "," IDENTIFIER )* ;

statement   ::=  exprStmt | printStmt | returnsStmt | ifStmt | forStmt | block ;
block       ::=  "{" declaration* "}" ;
exprStmt    ::=  expression ";" ;
printStmt   ::=  "print" expression ";" ;
returnStmt  ::=  "return" expression? ";" ;
ifStmt      ::=  "if" expression block ("else" block)? ;
forStmt     ::=  "for" ( expression | "var" IDENTIFIER "in" range ) block ;
```


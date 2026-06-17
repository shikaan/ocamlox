OCamlox
---

A `lox` implementation from
[Crafting Interpreters](https://craftinginterpreters.com/) in OCaml.

## Grammar

```
expression  ::=  comma 
comma       ::=  assignment ( ',' assignment )* 
assignment  ::=  IDENTIFIER '=' assignment | logic_or 
logic_or    ::=  logic_and ( 'or' logic_and )* 
logic_and   ::=  ternary ( 'and' ternary )* 
ternary     ::=  range ('?' ternary ':' ternary)? 
range       ::=  equality ('..' equality)? 
equality    ::=  comparison ( ( '!=' | '==' ) comparison )* 
comparison  ::=  term ( ( '>' | '>=' | '<' | '<=' ) term )* 
term        ::=  factor ( ( '-' | '+' ) factor )* 
factor      ::=  unary ( ( '/' | '*' ) unary )* 
unary       ::=  ( '!' | '-' ) unary | update
update      ::=  ( call | inst ) ( 'with' '{' ifields? '}' )?
call        ::=  primary ( '(' arguments? ')' | '.' IDENTIFIER )* 
  arguments ::=  assignment (',' assignment )* 
inst        ::=  IDENTIFIER '.{' ifields? '}' 
  ifields   ::=  field (';' field )* 
  field     ::=  IDENTIFIER '=' expression 
primary     ::=  NUMBER | STRING | 'true' | 'false' | 'nil' | '(' expression ')'
                 | IDENTIFIER 

program     ::=  declaration* EOF 
declaration ::=  fnDecl | varDecl | structDecl | statement 
statement   ::=  exprStmt | printStmt | ifStmt | forStmt | returnStmt | block 
block       ::=  '{' declaration* '}' 
exprStmt    ::=  expression ';' 
printStmt   ::=  'print' expression ';' 
returnStmt  ::=  'return' expression? ';' 
ifStmt      ::=  'if' expression block ('else' block)? 
forStmt     ::=  'for' ( expression | 'var' IDENTIFIER 'in' range ) block 
varDecl     ::=  'var' IDENTIFIER ( '=' expression )? ';' 
fnDecl      ::=  'fn' IDENTIFIER '(' params ')' block 
  params    ::=  IDENTIFIER ( ',' IDENTIFIER )* 
structDecl  ::=  'struct' IDENTIFIER '{' dfields '}' 
  dfields   ::=  IDENTIFIER ( ';' IDENTIFIER )* 
```


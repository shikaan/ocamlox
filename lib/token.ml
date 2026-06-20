type t = kind Located.t

and kind =
  | LeftParen
  | RightParen
  | LeftBrace
  | RightBrace
  | Comma
  | Dot
  | Range
  | Minus
  | Plus
  | Semicolon
  | Slash
  | Star
  | QuestionMark
  | Colon
  | Bang
  | BangEqual
  | Equal
  | EqualEqual
  | Greater
  | GreaterEqual
  | Less
  | LessEqual
  | Identifier of string
  | String of string
  | Number of float
  | And
  | Struct
  | With
  | Instantiation
  | Else
  | False
  | Fun
  | For
  | If
  | In
  | Nil
  | Or
  | Print
  | Return
  | True
  | Var
  | EOF

let equal (a : kind) (b : kind) = a = b

let to_string = function
  | LeftParen -> "("
  | RightParen -> ")"
  | LeftBrace -> "{"
  | RightBrace -> "}"
  | Comma -> ","
  | Dot -> "."
  | Minus -> "-"
  | Plus -> "+"
  | Semicolon -> ";"
  | Slash -> "/"
  | Star -> "*"
  | QuestionMark -> "?"
  | Colon -> ":"
  | Bang -> "!"
  | BangEqual -> "!="
  | Equal -> "="
  | EqualEqual -> "=="
  | Greater -> ">"
  | GreaterEqual -> ">="
  | Less -> "<"
  | LessEqual -> "<="
  | And -> "and"
  | Else -> "else"
  | False -> "false"
  | Fun -> "fn"
  | For -> "for"
  | If -> "if"
  | Nil -> "nil"
  | Or -> "or"
  | Print -> "print"
  | Return -> "return"
  | True -> "true"
  | Var -> "var"
  | EOF -> "EOF"
  | Identifier s -> s
  | String s -> "\"" ^ s ^ "\""
  | Number n -> string_of_float n
  | Range -> ".."
  | In -> "in"
  | Struct -> "struct"
  | With -> "with"
  | Instantiation -> "#{"

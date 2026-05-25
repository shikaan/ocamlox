module Kind = struct
  type t =
    | LeftParen
    | RightParen
    | LeftBrace
    | RightBrace
    | Comma
    | Dot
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
    | Class
    | Else
    | False
    | Fun
    | For
    | If
    | Nil
    | Or
    | Print
    | Return
    | Super
    | This
    | True
    | Var
    | While
    | EOF

  let equal (a : t) (b : t) = a = b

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
    | And -> "&&"
    | Class -> "class"
    | Else -> "else"
    | False -> "false"
    | Fun -> "fn"
    | For -> "for"
    | If -> "if"
    | Nil -> "nil"
    | Or -> "||"
    | Print -> "print"
    | Return -> "return"
    | Super -> "super"
    | This -> "this"
    | True -> "true"
    | Var -> "var"
    | While -> "while"
    | EOF -> "EOF"
    | Identifier s -> s
    | String s -> "\"" ^ s ^ "\""
    | Number n -> string_of_float n
end

type t = { kind : Kind.t; line : int }

let equal (a : t) (b : t) = a = b
let to_string { kind; _ } = Kind.to_string kind

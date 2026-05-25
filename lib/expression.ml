open Base

module Literal = struct
  type t = String of string | Number of float | True | False | Nil

  (** TODO: should this be an opt instead of throwing? Is there a legit case? *)
  let of_token (t : Token.t) =
    match t.kind with
    | Token.Kind.String s -> String s
    | Token.Kind.Number n -> Number n
    | Token.Kind.True -> True
    | Token.Kind.False -> False
    | Token.Kind.Nil -> Nil
    | _ -> invalid_arg "Literal.of_token: not a literal token"

  let to_string = function
    | String s -> "\"" ^ s ^ "\""
    | Number n -> Float.to_string n
    | True -> "true"
    | False -> "false"
    | Nil -> "nil"
end

module BinaryOperator = struct
  type t =
    | EqualEqual
    | BangEqual
    | Less
    | LessEqual
    | Greater
    | GreaterEqual
    | Plus
    | Minus
    | Star
    | Slash
    | Comma

  (** TODO: should this be an opt instead of throwing? Is there a legit case? *)
  let of_token (t : Token.t) =
    match t.kind with
    | Token.Kind.EqualEqual -> EqualEqual
    | Token.Kind.BangEqual -> BangEqual
    | Token.Kind.Less -> Less
    | Token.Kind.LessEqual -> LessEqual
    | Token.Kind.Greater -> Greater
    | Token.Kind.GreaterEqual -> GreaterEqual
    | Token.Kind.Plus -> Plus
    | Token.Kind.Minus -> Minus
    | Token.Kind.Star -> Star
    | Token.Kind.Slash -> Slash
    | Token.Kind.Comma -> Comma
    | _ -> invalid_arg "BinaryOperator.of_token: not a binary operator token"

  let to_string = function
    | EqualEqual -> "=="
    | BangEqual -> "!="
    | Less -> "<"
    | LessEqual -> "<="
    | Greater -> ">"
    | GreaterEqual -> ">="
    | Plus -> "+"
    | Minus -> "-"
    | Star -> "*"
    | Slash -> "/"
    | Comma -> ","
end

module UnaryOperator = struct
  type t = Minus | Bang

  (** TODO: should this be an opt instead of throwing? Is there a legit case? *)
  let of_token (t : Token.t) =
    match t.kind with
    | Token.Kind.Minus -> Minus
    | Token.Kind.Bang -> Bang
    | _ -> invalid_arg "UnaryOperator.of_token: not a unary operator token"

  let to_string = function Minus -> "-" | Bang -> "!"
end

type t =
  | Ternary of { left: t; mid: t; right: t } 
  | Binary of { left : t; operator : BinaryOperator.t; right : t }
  | Grouping of { expr : t }
  | Literal of { value : Literal.t }
  | Unary of { operator : UnaryOperator.t; right : t }

let rec to_string = function
  | Ternary { left; mid; right } ->
      Printf.sprintf "(if %s %s %s)"
        (to_string left) (to_string mid) (to_string right)
  | Binary { left; operator; right } ->
      Printf.sprintf "(%s %s %s)"
        (BinaryOperator.to_string operator)
        (to_string left) (to_string right)
  | Grouping { expr } -> Printf.sprintf "(%s)" (to_string expr)
  | Literal { value } -> Literal.to_string value
  | Unary { operator; right } ->
      Printf.sprintf "(%s %s)"
        (UnaryOperator.to_string operator)
        (to_string right)

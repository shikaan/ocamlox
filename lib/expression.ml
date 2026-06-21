open Base

module Literal = struct
  type t = String of string | Number of float | True | False | Nil

  (** TODO: should this be an opt instead of throwing? Is there a legit case? *)
  let of_token (t : Token.t) =
    match t.node with
    | Token.String s -> String s
    | Token.Number n -> Number n
    | Token.True -> True
    | Token.False -> False
    | Token.Nil -> Nil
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
    | Range

  (** TODO: should this be an opt instead of throwing? Is there a legit case? *)
  let of_token (t : Token.t) =
    match t.node with
    | Token.EqualEqual -> EqualEqual
    | Token.BangEqual -> BangEqual
    | Token.Less -> Less
    | Token.LessEqual -> LessEqual
    | Token.Greater -> Greater
    | Token.GreaterEqual -> GreaterEqual
    | Token.Plus -> Plus
    | Token.Minus -> Minus
    | Token.Star -> Star
    | Token.Slash -> Slash
    | Token.Comma -> Comma
    | Token.Range -> Range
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
    | Range -> ".."
end

module UnaryOperator = struct
  type t = Minus | Bang [@@deriving sexp, compare, hash]

  (** TODO: should this be an opt instead of throwing? Is there a legit case? *)
  let of_token (t : Token.t) =
    match t.node with
    | Token.Minus -> Minus
    | Token.Bang -> Bang
    | _ -> invalid_arg "UnaryOperator.of_token: not a unary operator token"

  let to_string = function Minus -> "-" | Bang -> "!"
end

module LogicalOperator = struct
  type t = And | Or [@@deriving sexp, compare, hash]

  let of_token (t : Token.t) =
    match t.node with
    | Token.And -> And
    | Token.Or -> Or
    | _ -> invalid_arg "LogicalOperator.of_token: not a logical operator token"

  let to_string = function And -> "and" | Or -> "or"
end

type t = expr Located.t

and expr =
  | Ternary of { left : t; mid : t; right : t }
  | Binary of { left : t; operator : BinaryOperator.t; right : t }
  | Grouping of { expr : t }
  | Literal of { value : Literal.t }
  | Variable of { name : string }
  | Assignment of { name : string; value : t }
  | Unary of { operator : UnaryOperator.t; right : t }
  | Logical of { left : t; operator : LogicalOperator.t; right : t }
  | Call of { callee : t; args : t list }
  | CreateRecord of { name : t; fields : (string * t) list }
  | UpdateRecord of { from : t; fields : (string * t) list }
  | AccessRecord of { record : t; field : string }

let rec to_string { Located.node; _ } =
  match node with
  | Ternary { left; mid; right } ->
      Printf.sprintf "%s ? %s : %s" (to_string left) (to_string mid)
        (to_string right)
  | Binary { left; operator; right } ->
      Printf.sprintf "%s %s %s" (to_string left)
        (BinaryOperator.to_string operator)
        (to_string right)
  | Logical { left; operator; right } ->
      Printf.sprintf "%s %s %s" (to_string left)
        (LogicalOperator.to_string operator)
        (to_string right)
  | Grouping { expr } -> Printf.sprintf "(%s)" (to_string expr)
  | Literal { value } -> Literal.to_string value
  | Variable { name } -> name
  | Assignment { name; value } ->
      Printf.sprintf "%s = %s" name (to_string value)
  | Unary { operator; right } ->
      Printf.sprintf "%s%s" (UnaryOperator.to_string operator) (to_string right)
  | Call { callee; args } ->
      Printf.sprintf "%s(%s)" (to_string callee)
        (List.map args ~f:to_string |> String.concat ~sep:", ")
  | CreateRecord { name; fields } ->
      Printf.sprintf "%s #{ %s }" (to_string name)
        (List.map fields ~f:(fun (k, v) -> k ^ ": " ^ to_string v)
        |> String.concat ~sep:", ")
  | AccessRecord { field } -> Printf.sprintf ".%s" field
  | UpdateRecord { from; fields } ->
      Printf.sprintf "%s with #{ %s }" (to_string from)
        (List.map fields ~f:(fun (k, v) -> k ^ ": " ^ to_string v)
        |> String.concat ~sep:", ")

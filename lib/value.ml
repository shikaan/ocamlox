open Base

type t = Nil | Boolean of bool | Number of float | String of string

let of_literal = function
  | Expression.Literal.String s -> String s
  | Expression.Literal.Number n -> Number n
  | Expression.Literal.True -> Boolean true
  | Expression.Literal.False -> Boolean false
  | Expression.Literal.Nil -> Nil

let to_string = function
  | Nil -> "nil"
  | Boolean t -> Bool.to_string t
  | Number n -> Float.to_string n
  | String s -> "\"" ^ s ^ "\""

let is_truthy = function Boolean b -> b | Nil -> false | _ -> true

let is_equal a b =
  match (a, b) with
  | Nil, Nil -> true
  | Nil, _ -> false
  | _, Nil -> false
  | Boolean a, Boolean b -> Bool.( = ) a b
  | Boolean a, _ -> false
  | _, Boolean a -> false
  | Number a, Number b -> Float.( = ) a b
  | Number a, _ -> false
  | _, Number a -> false
  | String a, String b -> String.( = ) a b

open Base

type t =
  | Nil
  | Boolean of bool
  | Number of float
  | String of string
  | Range of float * float
  | Function of { arity : int; fn : t list -> (t, Errors.t, t) Control.t }
  | Struct of string list
  | Record of (string, t) Hashtbl.t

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
  | Range (start, finish) -> Float.(to_string start ^ ".." ^ to_string finish)
  | Function _ -> "<function>"
  | Struct _ -> "<struct>"
  | Record _ -> "<record>"

let to_range = function
  | Range (a, b) -> Some (a, b)
  | Number n -> Some (n, n)
  | _ -> None

let is_truthy = function Boolean b -> b | Nil -> false | _ -> true

let rec equal a b =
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
  | Range (a, b), Range (c, d) -> Float.(a = c && b = d)
  | Range (a, b), _ -> false
  | _, Range (a, b) -> false
  | Function a, Function b -> Stdlib.( == ) a.fn b.fn
  | Function _, _ -> false
  | _, Function _ -> false
  | Struct a, Struct b -> List.equal String.equal a b
  | Struct _, _ -> false
  | _, Struct _ -> false
  | Record a, Record b -> Hashtbl.equal equal a b
  | Record _, _ -> false
  | _, Record _ -> false
  | String a, String b -> String.( = ) a b

open Base

type t =
  | Nil
  | Boolean of bool
  | Number of float
  | String of string
  | Range of float * float
  | Function of { arity : int; fn : t list -> (t, Errors.t, t) Control.t }
  | Struct of { name : string; fields : string list }
  | Record of (string, t) Hashtbl.t

let of_literal = function
  | Expression.Literal.String s -> String s
  | Expression.Literal.Number n -> Number n
  | Expression.Literal.True -> Boolean true
  | Expression.Literal.False -> Boolean false
  | Expression.Literal.Nil -> Nil

let type_name = function
  | Nil -> "nil"
  | Boolean _ -> "boolean"
  | Number _ -> "number"
  | String _ -> "string"
  | Range _ -> "range"
  | Function _ -> "function"
  | Struct _ -> "struct"
  | Record _ -> "record"

let rec to_string = function
  | Nil -> "nil"
  | Boolean t -> Bool.to_string t
  | Number n -> Float.to_string n
  | String s -> "\"" ^ s ^ "\""
  | Range (start, finish) -> Float.(to_string start ^ ".." ^ to_string finish)
  | Function _ -> "<function>"
  | Struct { name; fields } ->
      name ^ " {" ^ String.concat fields ~sep:", " ^ "}"
  | Record fields ->
      let list = Hashtbl.to_alist fields in
      let entries = List.map list ~f:(fun (k, v) -> k ^ ": " ^ to_string v) in
      "{" ^ String.concat entries ~sep:", " ^ "}"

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
  | Boolean a, Boolean b -> Bool.equal a b
  | Boolean a, _ -> false
  | _, Boolean a -> false
  | Number a, Number b -> Float.equal a b
  | Number a, _ -> false
  | _, Number a -> false
  | Range (a, b), Range (c, d) -> Float.(a = c && b = d)
  | Range (a, b), _ -> false
  | _, Range (a, b) -> false
  | Function a, Function b -> Stdlib.( == ) a.fn b.fn
  | Function _, _ -> false
  | _, Function _ -> false
  | Struct a, Struct b ->
      String.equal a.name b.name && List.equal String.equal a.fields b.fields
  | Struct _, _ -> false
  | _, Struct _ -> false
  | Record a, Record b -> Stdlib.( == ) a b
  | Record _, _ -> false
  | _, Record _ -> false
  | String a, String b -> String.equal a b

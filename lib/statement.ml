type t =
  | Expression of Expression.t
  | Print of Expression.t
  | Var of (string * Expression.t)

let to_string = function
  | Expression e -> Expression.to_string e
  | Print e -> Printf.sprintf "print %s" (Expression.to_string e)
  | Var (name, e) -> Printf.sprintf "%s = %s" name (Expression.to_string e)

open Base

type t =
  | Expression of Expression.t
  | Print of Expression.t
  | Var of (string * Expression.t)
  | Block of t list

let rec to_string = function
  | Expression e -> Expression.to_string e
  | Print e -> Printf.sprintf "print %s" (Expression.to_string e)
  | Var (name, e) -> Printf.sprintf "%s = %s" name (Expression.to_string e)
  | Block statements ->
      "{\n"
      ^ (List.map statements ~f:to_string |> String.concat ~sep:"\n")
      ^ "}"

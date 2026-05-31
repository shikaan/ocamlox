open Base

type t =
  | Expression of Expression.t
  | Print of Expression.t
  | Var of (string * Expression.t)
  | Block of t list
  | If of { condition : Expression.t; then_branch : t; else_branch : t option }

let rec to_string = function
  | Expression e -> Expression.to_string e
  | Print e -> Printf.sprintf "print %s" (Expression.to_string e)
  | Var (name, e) -> Printf.sprintf "%s = %s" name (Expression.to_string e)
  | Block statements ->
      "{\n"
      ^ (List.map statements ~f:to_string |> String.concat ~sep:"\n")
      ^ "}"
  | If { condition; then_branch; else_branch } ->
      let else_str =
        match else_branch with
        | None -> ""
        | Some s -> " else " ^ to_string s
      in
      Printf.sprintf "if %s %s%s" (Expression.to_string condition)
        (to_string then_branch) else_str

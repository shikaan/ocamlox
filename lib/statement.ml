open Base

type block = t list

and t =
  | Expression of Expression.t
  | Print of Expression.t
  | Var of { name : string; value : Expression.t }
  | Block of block
  | If of {
      condition : Expression.t;
      then_branch : block;
      else_branch : block option;
    }
  | For of { condition : Expression.t; body : block }
  | ForRange of { var : string; range : Expression.t; body : block }
  | Function of { name : string; params : string list; body : block }
  | Return of Expression.t Option.t

let rec to_string ?(indent = 0) s =
  String.make (indent * 2) ' '
  ^
  match s with
  | Expression e -> Expression.to_string e ^ ";"
  | Print e -> Printf.sprintf "print %s;" (Expression.to_string e)
  | Return e -> (
      match e with
      | Some e -> Printf.sprintf "return %s;" (Expression.to_string e)
      | None -> Printf.sprintf "return;")
  | Var { name; value } ->
      Printf.sprintf "%s = %s;" name (Expression.to_string value)
  | Block statements ->
      "{\n"
      ^ (List.map statements ~f:(to_string ~indent:(indent + 1))
        |> String.concat ~sep:"\n")
      ^ "\n}\n"
  | If { condition; then_branch; else_branch } ->
      let else_str =
        match else_branch with
        | None -> ""
        | Some s -> " else " ^ to_string (Block s)
      in
      Printf.sprintf "if %s %s%s"
        (Expression.to_string condition)
        (to_string (Block then_branch))
        else_str
  | For { condition; body } ->
      Printf.sprintf "for %s %s"
        (Expression.to_string condition)
        (to_string (Block body))
  | ForRange { var; range; body } ->
      Printf.sprintf "for var %s in %s %s" var
        (Expression.to_string range)
        (to_string (Block body))
  | Function { name; params; body } ->
      Printf.sprintf "fn %s(%s) %s" name
        (String.concat params ~sep:", ")
        (to_string (Block body))

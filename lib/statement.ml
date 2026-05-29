type t = Expression of Expression.t | Print of Expression.t

let to_string = function
  | Expression e -> Expression.to_string e
  | Print e -> Printf.sprintf "print %s" (Expression.to_string e)

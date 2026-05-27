open Base

type t =
  | UnexpectedToken of { line : int; token : char }
  | UnterminatedString of { line : int; partial : string }
  | InvalidNumber of { line : int; partial : string }
  | UnterminatedExpression of { line : int; expected : string }
  | InvalidExpression of { line : int; token : string }
  | UnexpectedType of { line : int; operator : string }

let to_string e src =
  let noline = "..." in
  let get_srcline l =
    let line_opt = List.nth (String.split_lines src) (l - 1) in
    Option.value line_opt ~default:noline
  in
  match e with
  | UnexpectedToken { line; token } ->
      Printf.sprintf "Unexpected Token '%c' at\n%2d | %s" token line
        (get_srcline line)
  | UnterminatedString { line; partial } ->
      Printf.sprintf "Unterminated string '%s' at\n%2d | %s" partial line
        (get_srcline line)
  | InvalidNumber { line; partial } ->
      Printf.sprintf "Invalid number '%s' at\n%2d | %s" partial line
        (get_srcline line)
  | UnterminatedExpression { line; expected } ->
      Printf.sprintf "Unterminated expression: expected %s at\n%2d | %s"
        expected line (get_srcline line)
  | InvalidExpression { line; token } ->
      Printf.sprintf "Invalid expression: got unexpected '%s' at\n%2d | %s"
        token line (get_srcline line)
  | UnexpectedType { operator; line } ->
      Printf.sprintf "Unexpected type for operator %s at\n%2d | %s" operator
        line (get_srcline line)

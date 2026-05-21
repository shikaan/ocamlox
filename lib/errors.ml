open Base

type t =
  | UnexpectedToken of { line : int; token : char }
  | UnterminatedString of { line : int; partial : string }
  | InvalidNumber of { line : int; partial : string }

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

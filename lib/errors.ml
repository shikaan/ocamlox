type t = 
  UnexpectedToken of {linenr: int; line: string; token: char } |
  UnterminatedString of {linenr: int; line: string; partial: string } |
  InvalidNumber of {linenr: int; line: string; partial: string }

let to_string = function
  | UnexpectedToken { linenr; line; token } ->
      Printf.sprintf "Unexpected Token '%c' at\n%2d | %s" token linenr line
  | UnterminatedString { linenr; line; partial } ->
      Printf.sprintf "Unterminated string '%s' at\n%2d | %s" partial linenr line
  | InvalidNumber { linenr; line; partial } ->
      Printf.sprintf "Invalid number '%s' at\n%2d | %s" partial linenr line

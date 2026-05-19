type t = UnexpectedTokenError of {linenr: int; line: string; msg: string }

let to_string = function
  | UnexpectedTokenError { linenr; line; msg } ->
      Printf.sprintf "Unexpected Token: %s\n %d | %s" msg linenr line

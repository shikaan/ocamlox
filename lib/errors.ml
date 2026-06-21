open Base

type t =
  | UnexpectedToken of { line : int; token : char }
  | UnterminatedString of { line : int; partial : string }
  | InvalidNumber of { line : int; partial : string }
  | UnterminatedStatement of { line : int; got : string; expected : string }
  | InvalidExpression of { line : int; got : string; expected : string }
  | InvalidDeclaration of { line : int; got : string; expected : string }
  | UnexpectedType of {
      line : int;
      operator : string;
      got : string;
      expected : string;
    }
  | UndefinedVariable of { line : int; name : string }
  | InvalidAssignment of { line : int }
  | TooManyArguments of { line : int; max : int }
  | NotCallable of { line : int; got : string }
  | NotStruct of { line : int; got : string }
  | NotRecord of { line : int; got : string }
  | InvalidArity of { got : int; expected : int; line : int }
  | RecursiveInitialization of { line : int }
  | InvalidField of { line : int }
  | InvalidRecord of { line : int }
  | NotSubrecord of { line : int; record : string }

let to_string e src =
  "Error: "
  ^
  let noline = "..." in
  let get_srcline l =
    let line_opt = List.nth (String.split_lines src) (l - 1) in
    Option.value line_opt ~default:noline
  in
  match e with
  | UnexpectedToken { line; token } ->
      Printf.sprintf "Unexpected character %c at\n%2d | %s" token line
        (get_srcline line)
  | UnterminatedString { line; partial } ->
      Printf.sprintf "Unterminated string %s at\n%2d | %s" partial line
        (get_srcline line)
  | InvalidNumber { line; partial } ->
      Printf.sprintf "Invalid number %s at\n%2d | %s" partial line
        (get_srcline line)
  | UnterminatedStatement { line; expected } ->
      Printf.sprintf "Unterminated statement: expected %s at\n%2d | %s" expected
        line (get_srcline line)
  | InvalidExpression { line; got; expected } ->
      Printf.sprintf "Invalid expression: got %s, expected %s at\n%2d | %s" got
        expected line (get_srcline line)
  | InvalidDeclaration { line; got; expected } ->
      Printf.sprintf "Invalid declaration: got %s, expected %s at\n%2d | %s" got
        expected line (get_srcline line)
  | UnexpectedType { operator; got; expected; line } ->
      Printf.sprintf "operator '%s' expects %s, got %s at\n%2d | %s" operator
        expected got line (get_srcline line)
  | UndefinedVariable { name; line } ->
      Printf.sprintf "Undefined variable %s at\n%2d | %s" name line
        (get_srcline line)
  | InvalidAssignment { line } ->
      Printf.sprintf "Invalid assignent at\n%2d | %s" line (get_srcline line)
  | TooManyArguments { line; max } ->
      Printf.sprintf "Calls cannot have more than %d arguments at\n%2d | %s" max
        line (get_srcline line)
  | NotCallable { line; got } ->
      Printf.sprintf
        "cannot call a %s; only functions are callable at\n%2d | %s" got line
        (get_srcline line)
  | NotStruct { line; got } ->
      Printf.sprintf
        "cannot instantiate a %s; only a struct type precedes '#{…}' at\n\
         %2d | %s"
        got line (get_srcline line)
  | NotRecord { line; got } ->
      Printf.sprintf
        "cannot access a field of a %s; only records have fields at\n%2d | %s"
        got line (get_srcline line)
  | NotSubrecord { line; record } ->
      Printf.sprintf "Provided record is not a subrecord of %s at\n%2d | %s"
        record line (get_srcline line)
  | InvalidArity { got; expected; line } ->
      Printf.sprintf "Unexpected arity: got %d expected %d at\n%2d | %s" got
        expected line (get_srcline line)
  | RecursiveInitialization { line } ->
      Printf.sprintf "Cannot read variable in its own initializer\n%2d | %s"
        line (get_srcline line)
  | InvalidField { line } ->
      Printf.sprintf "Invalid field declaration at\n%2d | %s" line
        (get_srcline line)
  | InvalidRecord { line } ->
      Printf.sprintf "Invalid record initialization at\n%2d | %s" line
        (get_srcline line)

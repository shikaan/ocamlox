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
  let get_srcline l =
    let line_opt = List.nth (String.split_lines src) (l - 1) in
    Option.value line_opt ~default:"..."
  in
  (* Every message follows the same shape: a lowercase description, then the
     location. Concrete source lexemes are wrapped in single quotes; type names
     and category words are left bare. *)
  let located line message =
    Printf.sprintf "Error: %s at\n%2d | %s" message line (get_srcline line)
  in
  match e with
  | UnexpectedToken { line; token } ->
      located line (Printf.sprintf "unexpected character '%c'" token)
  | UnterminatedString { line; partial } ->
      located line (Printf.sprintf "unterminated string '%s'" partial)
  | InvalidNumber { line; partial } ->
      located line (Printf.sprintf "invalid number '%s'" partial)
  | UnterminatedStatement { line; got; expected } ->
      located line
        (Printf.sprintf "unterminated statement: expected '%s', got '%s'"
           expected got)
  | InvalidExpression { line; got; expected } ->
      located line
        (Printf.sprintf "invalid expression: expected '%s', got '%s'" expected
           got)
  | InvalidDeclaration { line; got; expected } ->
      located line
        (Printf.sprintf "invalid declaration: expected '%s', got '%s'" expected
           got)
  | UnexpectedType { operator; got; expected; line } ->
      located line
        (Printf.sprintf "operator '%s': expected %s, got %s" operator expected
           got)
  | UndefinedVariable { name; line } ->
      located line (Printf.sprintf "undefined variable '%s'" name)
  | InvalidAssignment { line } ->
      located line
        "invalid assignment target; the left side of '=' must be a variable"
  | TooManyArguments { line; max } ->
      located line
        (Printf.sprintf "too many arguments; a call may have at most %d" max)
  | NotCallable { line; got } ->
      located line
        (Printf.sprintf "cannot call a %s; only functions are callable" got)
  | NotStruct { line; got } ->
      located line
        (Printf.sprintf
           "cannot instantiate a %s; only a struct type precedes '#{…}'" got)
  | NotRecord { line; got } ->
      located line
        (Printf.sprintf "cannot access a field of a %s; only records have fields"
           got)
  | NotSubrecord { line; record } ->
      located line (Printf.sprintf "not a subrecord of '%s'" record)
  | InvalidArity { got; expected; line } ->
      located line
        (Printf.sprintf "wrong number of arguments: expected %d, got %d"
           expected got)
  | RecursiveInitialization { line } ->
      located line "cannot read variable in its own initializer"
  | InvalidField { line } -> located line "invalid field declaration"
  | InvalidRecord { line } -> located line "invalid record initialization"

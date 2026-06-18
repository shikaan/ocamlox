open Base
open Result

let is_word_start_char c = Char.(is_alpha c || equal '_' c)
let is_word_char c = is_word_start_char c || Char.is_digit c
let is_digit_char c = Char.(is_digit c || equal '.' c)

let scan src =
  let line = ref 1 in
  let pos = ref 0 in

  let peek ?(delta = 0) () =
    let pos = !pos + delta in
    if pos < String.length src then Some src.[pos] else None
  in
  let read () = Option.map (peek ()) ~f:(fun c -> Int.incr pos; c) in
  let tok t : Token.t option = Some (Located.create t !line) in

  let scan_token () =
    let match_next next =
      match peek () with
      | Some c when Char.equal c next -> Int.incr pos; true
      | _ -> false
    in

    let twochar_op next yes no = tok (if match_next next then yes else no) in

    let rec skip_line () =
      match peek () with
      | Some '\n' -> None
      | None -> None
      | _ -> Int.incr pos; skip_line ()
    in

    let string () =
      let start_line = !line in
      let buf = Buffer.create 8 in
      let rec loop () =
        match read () with
        | Some '"' ->
            Ok
              (Some
                 (Located.create
                    (Token.String (Buffer.contents buf))
                    start_line))
        | Some '\n' -> Int.incr line; Buffer.add_char buf '\n'; loop ()
        | Some c -> Buffer.add_char buf c; loop ()
        | None ->
            let partial = Buffer.contents buf in
            Error (Errors.UnterminatedString { line = !line; partial })
      in
      loop ()
    in

    let number last_char =
      let buf = Buffer.create 8 in
      Buffer.add_char buf last_char;

      let to_number () =
        match Float.of_string_opt (Buffer.contents buf) with
        | Some n -> (
            match peek () with
            | Some c when is_word_char c ->
                Error (Errors.UnexpectedToken { line = !line; token = c })
            | _ -> Ok (tok (Token.Number n)))
        | None ->
            Error
              (Errors.InvalidNumber
                 { line = !line; partial = Buffer.contents buf })
      in

      let rec loop () =
        match peek () with
        | Some c when Char.is_digit c ->
            Buffer.add_char buf c; Int.incr pos; loop ()
        | Some '.' -> (
            match peek ~delta:1 () with
            | Some '.' -> to_number ()
            | _ -> Buffer.add_char buf '.'; Int.incr pos; loop ())
        | Some _ | None -> to_number ()
      in
      loop ()
    in

    let word last_char =
      let buf = Buffer.create 8 in
      let rec loop prev_char =
        Buffer.add_char buf prev_char;
        match peek () with
        | Some c when is_word_char c -> Int.incr pos; loop c
        | Some _ | None -> Buffer.contents buf
      in
      loop last_char
    in

    match read () with
    | None -> Ok (tok Token.EOF)
    | Some '(' -> Ok (tok Token.LeftParen)
    | Some ')' -> Ok (tok Token.RightParen)
    | Some '{' -> Ok (tok Token.LeftBrace)
    | Some '}' -> Ok (tok Token.RightBrace)
    | Some ',' -> Ok (tok Token.Comma)
    | Some '-' -> Ok (tok Token.Minus)
    | Some '+' -> Ok (tok Token.Plus)
    | Some ';' -> Ok (tok Token.Semicolon)
    | Some '*' -> Ok (tok Token.Star)
    | Some '?' -> Ok (tok Token.QuestionMark)
    | Some ':' -> Ok (tok Token.Colon)
    | Some '!' -> Ok (twochar_op '=' Token.BangEqual Token.Bang)
    | Some '.' -> Ok (twochar_op '.' Token.Range Token.Dot)
    | Some '=' -> Ok (twochar_op '=' Token.EqualEqual Token.Equal)
    | Some '<' -> Ok (twochar_op '=' Token.LessEqual Token.Less)
    | Some '>' -> Ok (twochar_op '=' Token.GreaterEqual Token.Greater)
    | Some '/' -> Ok (if match_next '/' then skip_line () else tok Token.Slash)
    | Some '#' ->
        if match_next '{' then Ok (tok Token.Instantiation)
        else Error (Errors.UnexpectedToken { line = !line; token = '#' })
    | Some ' ' | Some '\r' | Some '\t' -> Ok None
    | Some '\n' -> Int.incr line; Ok None
    | Some '"' -> string ()
    | Some c when Char.is_digit c -> number c
    | Some c when is_word_start_char c -> (
        match word c with
        | "and" -> Ok (tok Token.And)
        | "struct" -> Ok (tok Token.Struct)
        | "else" -> Ok (tok Token.Else)
        | "false" -> Ok (tok Token.False)
        | "for" -> Ok (tok Token.For)
        | "fn" -> Ok (tok Token.Fun)
        | "if" -> Ok (tok Token.If)
        | "nil" -> Ok (tok Token.Nil)
        | "or" -> Ok (tok Token.Or)
        | "print" -> Ok (tok Token.Print)
        | "return" -> Ok (tok Token.Return)
        | "with" -> Ok (tok Token.With)
        | "true" -> Ok (tok Token.True)
        | "var" -> Ok (tok Token.Var)
        | "in" -> Ok (tok Token.In)
        | s -> Ok (tok (Token.Identifier s)))
    | Some c -> Error (Errors.UnexpectedToken { line = !line; token = c })
  in

  let rec loop tokens =
    scan_token () >>= function
    | None -> loop tokens (* keep going *)
    | Some { node = Token.EOF; line } ->
        Ok (List.rev (Located.create Token.EOF line :: tokens))
    | Some token -> loop (token :: tokens)
  in
  loop []

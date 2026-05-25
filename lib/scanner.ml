open Base

let is_word_start_char c = Char.(is_alpha c || equal '_' c)
let is_word_char c = is_word_start_char c || Char.is_digit c
let is_digit_char c = Char.(is_digit c || equal '.' c)

let scan src =
  let line = ref 1 in
  let pos = ref 0 in

  let peek () = if !pos < String.length src then Some src.[!pos] else None in
  let read () = Option.map (peek ()) ~f:(fun c -> Int.incr pos; c) in
  let tok t : Token.t option = Some { kind = t; line = !line } in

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
                 {
                   Token.kind = Token.Kind.String (Buffer.contents buf);
                   line = start_line;
                 })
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
      let rec loop prev_char =
        Buffer.add_char buf prev_char;
        match peek () with
        | Some c when is_digit_char c -> Int.incr pos; loop c
        | Some _ | None -> (
            match Float.of_string_opt (Buffer.contents buf) with
            | Some n -> (
                match peek () with
                | Some c when is_word_char c ->
                    Error (Errors.UnexpectedToken { line = !line; token = c })
                | _ -> Ok (tok (Token.Kind.Number n)))
            | None ->
                Error
                  (Errors.InvalidNumber
                     { line = !line; partial = Buffer.contents buf }))
      in
      loop last_char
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
    | None -> Ok (tok Token.Kind.EOF)
    | Some '(' -> Ok (tok Token.Kind.LeftParen)
    | Some ')' -> Ok (tok Token.Kind.RightParen)
    | Some '{' -> Ok (tok Token.Kind.LeftBrace)
    | Some '}' -> Ok (tok Token.Kind.RightBrace)
    | Some ',' -> Ok (tok Token.Kind.Comma)
    | Some '.' -> Ok (tok Token.Kind.Dot)
    | Some '-' -> Ok (tok Token.Kind.Minus)
    | Some '+' -> Ok (tok Token.Kind.Plus)
    | Some ';' -> Ok (tok Token.Kind.Semicolon)
    | Some '*' -> Ok (tok Token.Kind.Star)
    | Some '?' -> Ok (tok Token.Kind.QuestionMark)
    | Some ':' -> Ok (tok Token.Kind.Colon)
    | Some '!' -> Ok (twochar_op '=' Token.Kind.BangEqual Token.Kind.Bang)
    | Some '=' -> Ok (twochar_op '=' Token.Kind.EqualEqual Token.Kind.Equal)
    | Some '<' -> Ok (twochar_op '=' Token.Kind.LessEqual Token.Kind.Less)
    | Some '>' -> Ok (twochar_op '=' Token.Kind.GreaterEqual Token.Kind.Greater)
    | Some '/' ->
        Ok (if match_next '/' then skip_line () else tok Token.Kind.Slash)
    | Some ' ' | Some '\r' | Some '\t' -> Ok None
    | Some '\n' -> Int.incr line; Ok None
    | Some '"' -> string ()
    | Some c when Char.is_digit c -> number c
    | Some c when is_word_start_char c -> (
        match word c with
        | "and" -> Ok (tok Token.Kind.And)
        | "class" -> Ok (tok Token.Kind.Class)
        | "else" -> Ok (tok Token.Kind.Else)
        | "false" -> Ok (tok Token.Kind.False)
        | "for" -> Ok (tok Token.Kind.For)
        | "fn" -> Ok (tok Token.Kind.Fun)
        | "if" -> Ok (tok Token.Kind.If)
        | "nil" -> Ok (tok Token.Kind.Nil)
        | "or" -> Ok (tok Token.Kind.Or)
        | "print" -> Ok (tok Token.Kind.Print)
        | "return" -> Ok (tok Token.Kind.Return)
        | "super" -> Ok (tok Token.Kind.Super)
        | "this" -> Ok (tok Token.Kind.This)
        | "true" -> Ok (tok Token.Kind.True)
        | "var" -> Ok (tok Token.Kind.Var)
        | "while" -> Ok (tok Token.Kind.While)
        | s -> Ok (tok (Token.Kind.Identifier s)))
    | Some c -> Error (Errors.UnexpectedToken { line = !line; token = c })
  in

  let rec loop tokens =
    Result.(
      scan_token () >>= function
      | None -> loop tokens (* keep going *)
      | Some { kind = Token.Kind.EOF; line } ->
          Ok (List.rev (Token.{ kind = Kind.EOF; line } :: tokens))
      | Some token -> loop (token :: tokens))
  in
  loop []

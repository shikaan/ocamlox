open Base

let is_word_start_char c = Char.(is_alpha c || equal '_' c)
let is_word_char c = is_word_start_char c || Char.is_digit c
let is_digit_char c = Char.(is_digit c || equal '.' c)

let scan src =
  let line = ref 1 in
  let pos = ref 0 in

  let peek () = if !pos < String.length src then Some src.[!pos] else None in

  let read () = Option.map (peek ()) ~f:(fun c -> Int.incr pos; c) in

  let scan_token () =
    let match_next next =
      match peek () with
      | Some c when Char.equal c next -> Int.incr pos; true
      | _ -> false
    in

    let twochar_op next yes no = Some (if match_next next then yes else no) in

    let rec skip_line () =
      match peek () with
      | Some '\n' -> None
      | None -> None
      | _ -> Int.incr pos; skip_line ()
    in

    let string () =
      let buf = Buffer.create 8 in
      let rec loop () =
        match read () with
        | Some '"' -> Ok (Some (TokenType.String (Buffer.contents buf)))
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
                | _ -> Ok (Some (TokenType.Number n)))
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
    | None -> Ok (Some TokenType.EOF)
    | Some '(' -> Ok (Some TokenType.LeftParen)
    | Some ')' -> Ok (Some TokenType.RightParen)
    | Some '{' -> Ok (Some TokenType.LeftBrace)
    | Some '}' -> Ok (Some TokenType.RightBrace)
    | Some ',' -> Ok (Some TokenType.Comma)
    | Some '.' -> Ok (Some TokenType.Dot)
    | Some '-' -> Ok (Some TokenType.Minus)
    | Some '+' -> Ok (Some TokenType.Plus)
    | Some ';' -> Ok (Some TokenType.Semicolon)
    | Some '*' -> Ok (Some TokenType.Star)
    | Some '!' -> Ok (twochar_op '=' TokenType.BangEqual TokenType.Bang)
    | Some '=' -> Ok (twochar_op '=' TokenType.EqualEqual TokenType.Equal)
    | Some '<' -> Ok (twochar_op '=' TokenType.LessEqual TokenType.Less)
    | Some '>' -> Ok (twochar_op '=' TokenType.GreaterEqual TokenType.Greater)
    | Some '/' ->
        Ok (if match_next '/' then skip_line () else Some TokenType.Slash)
    | Some ' ' | Some '\r' | Some '\t' -> Ok None
    | Some '\n' -> Int.incr line; Ok None
    | Some '"' -> string ()
    | Some c when Char.is_digit c -> number c
    | Some c when is_word_start_char c -> (
        match word c with
        | "and" -> Ok (Some TokenType.And)
        | "class" -> Ok (Some TokenType.Class)
        | "else" -> Ok (Some TokenType.Else)
        | "false" -> Ok (Some TokenType.False)
        | "for" -> Ok (Some TokenType.For)
        | "fn" -> Ok (Some TokenType.Fun)
        | "if" -> Ok (Some TokenType.If)
        | "nil" -> Ok (Some TokenType.Nil)
        | "or" -> Ok (Some TokenType.Or)
        | "print" -> Ok (Some TokenType.Print)
        | "return" -> Ok (Some TokenType.Return)
        | "super" -> Ok (Some TokenType.Super)
        | "this" -> Ok (Some TokenType.This)
        | "true" -> Ok (Some TokenType.True)
        | "var" -> Ok (Some TokenType.Var)
        | "while" -> Ok (Some TokenType.While)
        | s -> Ok (Some (TokenType.Identifier s)))
    | Some c -> Error (Errors.UnexpectedToken { line = !line; token = c })
  in

  let rec loop tokens =
    Result.(
      scan_token () >>= function
      | None -> loop tokens (* keep going *)
      | Some TokenType.EOF -> Ok (List.rev (TokenType.EOF :: tokens))
      | Some token -> loop (token :: tokens))
  in
  loop []

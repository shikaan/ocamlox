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
        | Some '"' -> Ok (Some (Token.String (Buffer.contents buf)))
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
                | _ -> Ok (Some (Token.Number n)))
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
    | None -> Ok (Some Token.EOF)
    | Some '(' -> Ok (Some Token.LeftParen)
    | Some ')' -> Ok (Some Token.RightParen)
    | Some '{' -> Ok (Some Token.LeftBrace)
    | Some '}' -> Ok (Some Token.RightBrace)
    | Some ',' -> Ok (Some Token.Comma)
    | Some '.' -> Ok (Some Token.Dot)
    | Some '-' -> Ok (Some Token.Minus)
    | Some '+' -> Ok (Some Token.Plus)
    | Some ';' -> Ok (Some Token.Semicolon)
    | Some '*' -> Ok (Some Token.Star)
    | Some '!' -> Ok (twochar_op '=' Token.BangEqual Token.Bang)
    | Some '=' -> Ok (twochar_op '=' Token.EqualEqual Token.Equal)
    | Some '<' -> Ok (twochar_op '=' Token.LessEqual Token.Less)
    | Some '>' -> Ok (twochar_op '=' Token.GreaterEqual Token.Greater)
    | Some '/' -> Ok (if match_next '/' then skip_line () else Some Token.Slash)
    | Some ' ' | Some '\r' | Some '\t' -> Ok None
    | Some '\n' -> Int.incr line; Ok None
    | Some '"' -> string ()
    | Some c when Char.is_digit c -> number c
    | Some c when is_word_start_char c -> (
        match word c with
        | "and" -> Ok (Some Token.And)
        | "class" -> Ok (Some Token.Class)
        | "else" -> Ok (Some Token.Else)
        | "false" -> Ok (Some Token.False)
        | "for" -> Ok (Some Token.For)
        | "fn" -> Ok (Some Token.Fun)
        | "if" -> Ok (Some Token.If)
        | "nil" -> Ok (Some Token.Nil)
        | "or" -> Ok (Some Token.Or)
        | "print" -> Ok (Some Token.Print)
        | "return" -> Ok (Some Token.Return)
        | "super" -> Ok (Some Token.Super)
        | "this" -> Ok (Some Token.This)
        | "true" -> Ok (Some Token.True)
        | "var" -> Ok (Some Token.Var)
        | "while" -> Ok (Some Token.While)
        | s -> Ok (Some (Token.Identifier s)))
    | Some c -> Error (Errors.UnexpectedToken { line = !line; token = c })
  in

  let rec loop tokens =
    Result.(
      scan_token () >>= function
      | None -> loop tokens (* keep going *)
      | Some Token.EOF -> Ok (List.rev (Token.EOF :: tokens))
      | Some token -> loop (token :: tokens))
  in
  loop []

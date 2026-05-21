open Base

type cursor = { src : string; mutable line : int; mutable pos : int }

let is_word_start_char c = Char.(is_alpha c || equal '_' c)
let is_word_char c = is_word_start_char c || Char.is_digit c
let is_digit_char c = Char.(is_digit c || equal '.' c)

let scan src =
  let cur = { src; line = 1; pos = 0 } in

  let advance' _ = cur.pos <- cur.pos + 1 in

  let peek' _ =
    if cur.pos < String.length src then Some (String.get src cur.pos) else None
  in

  let read' _ =
    match peek' () with
    | Some c ->
        advance' ();
        Some c
    | None -> None
  in

  let line' nr =
    match List.nth (String.split_lines src) (nr - 1) with
    | None -> ""
    | Some l -> l
  in

  let scan_token' () =
    let match_next'' next =
      match peek' () with
      | Some c when Char.equal c next ->
          advance' ();
          true
      | _ -> false
    in
    let twochar_op'' next no yes =
      if match_next'' next then Some yes else Some no
    in
    let rec skip_line'' _ =
      match peek' () with
      | Some '\n' -> None
      | None -> None
      | _ ->
          advance' ();
          skip_line'' ()
    in
    let rec string'' ?buffer () =
      let buf = Option.value buffer ~default:(Buffer.create 8) in
      match read' () with
      | Some '"' ->
          Ok (Some (TokenType.String (Buffer.contents buf)))
      | Some '\n' ->
          cur.line <- cur.line + 1;
          Buffer.add_char buf '\n';
          string'' ~buffer:buf ()
      | Some c ->
          Buffer.add_char buf c;
          string'' ~buffer:buf ()
      | None ->
          Error
            (Errors.UnterminatedString
               {
                 linenr = cur.line;
                 line = line' cur.line;
                 partial = Buffer.contents buf;
               })
    in

    let rec number'' ?buffer last_char =
      let buf = Option.value buffer ~default:(Buffer.create 8) in
      Buffer.add_char buf last_char;
      match peek' () with
      | Some c when is_digit_char c ->
          advance' ();
          number'' ~buffer:buf c
      | Some _ | None -> (
          match Float.of_string_opt (Buffer.contents buf) with
          | Some n -> (
              match peek' () with
              | Some c when is_word_char c ->
                  Error
                    (Errors.UnexpectedToken
                       { linenr = cur.line; line = line' cur.line; token = c })
              | _ -> Ok (Some (TokenType.Number n)))
          | None ->
              Error
                (Errors.InvalidNumber
                   {
                     linenr = cur.line;
                     line = line' cur.line;
                     partial = Buffer.contents buf;
                   }))
    in

    let rec word'' ?buffer last_char =
      let buf = Option.value buffer ~default:(Buffer.create 8) in
      Buffer.add_char buf last_char;
      match peek' () with
      | Some c when is_word_char c ->
          advance' ();
          word'' ~buffer:buf c
      | Some _ | None -> Buffer.contents buf
    in

    match read' () with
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
    | Some '!' -> Ok (twochar_op'' '=' TokenType.Bang TokenType.BangEqual)
    | Some '=' -> Ok (twochar_op'' '=' TokenType.Equal TokenType.EqualEqual)
    | Some '<' -> Ok (twochar_op'' '=' TokenType.Less TokenType.LessEqual)
    | Some '>' -> Ok (twochar_op'' '=' TokenType.Greater TokenType.GreaterEqual)
    | Some '/' ->
        Ok (if match_next'' '/' then skip_line'' () else Some TokenType.Slash)
    | Some ' ' | Some '\r' | Some '\t' -> Ok None
    | Some '\n' ->
        cur.line <- cur.line + 1;
        Ok None
    | Some '"' -> string'' ()
    | Some c when (Char.is_digit c) -> number'' c
    | Some c when (is_word_start_char c) ->
        (match word'' c with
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
        | s -> Ok (Some (TokenType.Identifier s))
        )
    | Some c ->
        Error
          (Errors.UnexpectedToken
             { linenr = cur.line; line = line' cur.line; token = c })
  in

  let rec scan' tokens =
    match scan_token' () with
    | Error e -> Error e
    | Ok t -> (
        match t with
        | None -> scan' tokens (* keep going *)
        | Some TokenType.EOF -> Ok (List.rev (TokenType.EOF :: tokens))
        | Some t -> scan' (t :: tokens))
  in
  scan' []

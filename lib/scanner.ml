open Base

type cursor = { src : string; mutable linenr : int; mutable pos : int }

(** Returns true if char is allowed in keywords and identifiers *)
let is_word_char c = Char.is_alpha c || Char.equal c '_'

let scan src =
  let cur = { src; linenr = 1; pos = 0 } in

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

  let scan_token' () =
    let match_next'' next =
      match peek' () with
      | Some c when Char.equal c next ->
          advance' ();
          true
      | _ -> false
    in
    let compounds'' next no yes =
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
    | Some '!' -> Ok (compounds'' '=' TokenType.Bang TokenType.BangEqual)
    | Some '=' -> Ok (compounds'' '=' TokenType.Equal TokenType.EqualEqual)
    | Some '<' -> Ok (compounds'' '=' TokenType.Less TokenType.LessEqual)
    | Some '>' -> Ok (compounds'' '=' TokenType.Greater TokenType.GreaterEqual)
    | Some '/' ->
        Ok (if match_next'' '/' then skip_line'' () else Some TokenType.Slash)
    | Some ' ' | Some '\r' | Some '\t' -> Ok None
    | Some '\n' ->
        cur.linenr <- cur.linenr + 1;
        Ok None
    | Some _ ->
        Error
          (Errors.UnexpectedTokenError
             { linenr = cur.linenr; line = ""; msg = "Unexpected character." })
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

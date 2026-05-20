open Base

type cursor = { src : string; mutable linenr : int; mutable pos : int }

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
    let compound'' next first couple =
      match peek' () with
      | Some c when Char.equal c next -> advance' (); Some couple
      | _ -> Some first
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
    | Some '!' -> Ok (compound'' '=' TokenType.Bang TokenType.BangEqual)
    | Some '=' -> Ok (compound'' '=' TokenType.Equal TokenType.EqualEqual)
    | Some '<' -> Ok (compound'' '=' TokenType.Less TokenType.LessEqual)
    | Some '>' -> Ok (compound'' '=' TokenType.Greater TokenType.GreaterEqual)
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

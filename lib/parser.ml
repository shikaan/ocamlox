open Base
open Expression
open Errors

let parse tokens =
  let pos = ref 0 in
  let peek () = List.nth tokens !pos in

  let last_line =
    Option.(List.last tokens >>= fun (l : Token.t) -> some l.line)
  in

  let binary inner tokens =
    let cmp (t : Token.t) = List.mem tokens t.node ~equal:Token.equal in
    let rec loop left =
      match peek () with
      | Some tok when cmp tok -> (
          let operator = BinaryOperator.of_token tok in
          let line = tok.line in
          Int.incr pos;
          match inner () with
          | Ok right -> loop Token.{ node = Binary { left; operator; right }; line }
          | Error e -> Error e)
      | _ -> Ok left
    in
    Result.(inner () >>= loop)
  in

  let rec primary () =
    match peek () with
    | Some ({ node = Token.Number _ } as t)
    | Some ({ node = Token.String _ } as t)
    | Some ({ node = Token.True } as t)
    | Some ({ node = Token.False } as t)
    | Some ({ node = Token.Nil } as t) ->
        Int.incr pos;
        Ok Token.{ node = Literal { value = Literal.of_token t }; line = t.line }
    | Some { node = Token.LeftParen; line } -> (
        Int.incr pos;
        Result.(
          expression () >>= fun expr ->
          match peek () with
          | Some { node = Token.RightParen; _ } ->
              Int.incr pos;
              Ok Token.{ node = Grouping { expr }; line }
          | _ -> Error (UnterminatedExpression { line; expected = ")" })))
    | Some { node = k; line } ->
        Error (InvalidExpression { line; token = Token.to_string k })
    | None -> invalid_arg "out of bounds"
  and unary () =
    match peek () with
    | Some ({ node = Token.Bang } as t)
    | Some ({ node = Token.Minus } as t) ->
        Int.incr pos;
        Result.(
          unary () >>= fun right ->
          Ok
            Token.{
              node = Unary { operator = UnaryOperator.of_token t; right };
              line = t.line;
            })
    | _ -> primary ()
  and factor () = binary unary Token.[ Slash; Star ]
  and term () = binary factor Token.[ Minus; Plus ]
  and comparison () =
    binary term Token.[ Greater; GreaterEqual; Less; LessEqual ]
  and equality () = binary comparison Token.[ BangEqual; EqualEqual ]
  and ternary () =
    Result.(
      equality () >>= fun left ->
      match peek () with
      | Some { node = Token.QuestionMark; line } -> (
          Int.incr pos;
          ternary () >>= fun mid ->
          match peek () with
          | Some { node = Token.Colon; _ } ->
              Int.incr pos;
              ternary () >>= fun right ->
              Ok Token.{ node = Ternary { left; mid; right }; line }
          | Some { node; line } ->
              let token = Token.to_string node in
              Error (Errors.InvalidExpression { line; token })
          | None ->
              Error
                (Errors.UnterminatedExpression
                   { line = Option.value_exn last_line; expected = ":" }))
      | _ -> Ok left)
  and comma () = binary ternary Token.[ Comma ]
  and expression () = comma () in

  expression ()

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
    let cmp (t : Token.t) = List.mem tokens t.kind ~equal:Token.Kind.equal in
    let rec loop left =
      match peek () with
      | Some tok when cmp tok -> (
          let operator = BinaryOperator.of_token tok in
          Int.incr pos;
          match inner () with
          | Ok right -> loop (Binary { left; operator; right })
          | Error e -> Error e)
      | _ -> Ok left
    in
    Result.(inner () >>= loop)
  in

  let rec primary () =
    match peek () with
    | Some ({ kind = Token.Kind.Number _ } as t)
    | Some ({ kind = Token.Kind.String _ } as t)
    | Some ({ kind = Token.Kind.True } as t)
    | Some ({ kind = Token.Kind.False } as t)
    | Some ({ kind = Token.Kind.Nil } as t) ->
        Int.incr pos;
        Ok (Literal { value = Literal.of_token t })
    | Some { kind = Token.Kind.LeftParen; line } -> (
        Int.incr pos;
        Result.(
          expression () >>= fun expr ->
          match peek () with
          | Some { kind = Token.Kind.RightParen } ->
              Int.incr pos;
              Ok (Grouping { expr })
          | _ -> Error (UnterminatedExpression { line; expected = ")" })))
    | Some { kind = k; line } ->
        Error (InvalidExpression { line; token = Token.Kind.to_string k })
    | None -> invalid_arg "out of bounds"
  and unary () =
    match peek () with
    | Some ({ kind = Token.Kind.Bang } as t)
    | Some ({ kind = Token.Kind.Minus } as t) ->
        Int.incr pos;
        Result.(
          unary () >>= fun right ->
          Ok (Unary { operator = UnaryOperator.of_token t; right }))
    | _ -> primary ()
  and factor () = binary unary Token.Kind.[ Slash; Star ]
  and term () = binary factor Token.Kind.[ Minus; Plus ]
  and comparison () =
    binary term Token.Kind.[ Greater; GreaterEqual; Less; LessEqual ]
  and equality () = binary comparison Token.Kind.[ BangEqual; EqualEqual ]
  and ternary () =
    Result.(
      equality () >>= fun left ->
      match peek () with
      | Some { kind = Token.Kind.QuestionMark } -> (
          Int.incr pos;
          ternary () >>= fun mid ->
          match peek () with
          | Some { kind = Token.Kind.Colon } ->
              Int.incr pos;
              ternary () >>= fun right ->
              Ok (Ternary { left; mid; right })
          | Some { kind; line } ->
              let token = Token.Kind.to_string kind in
              Error (Errors.InvalidExpression { line; token })
          | None ->
              Error
                (Errors.UnterminatedExpression
                   { line = Option.value_exn last_line; expected = ":" }))
      | _ -> Ok left)
  and comma () = binary ternary Token.Kind.[ Comma ]
  and expression () = comma () in

  expression ()

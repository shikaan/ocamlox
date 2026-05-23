open Base
open Expression

let parse tokens =
  let pos = ref 0 in
  let peek () = List.nth tokens !pos in

  let binary inner tokens =
    let cmp t = List.mem tokens t ~equal:Token.equals in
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
    | Some (Token.Number _ as t)
    | Some (Token.String _ as t)
    | Some (Token.True as t)
    | Some (Token.False as t)
    | Some (Token.Nil as t) ->
        Ok (Literal { value = Literal.of_token t })
    | Some Token.LeftParen -> (
        Int.incr pos;
        Result.(
          expression () >>= fun expr ->
          match peek () with
          | Some Token.RightParen ->
              Int.incr pos;
              Ok (Grouping { expr })
          | _ -> Error "Expected ) after expression.")
        (* TODO: Line nr *))
    | _ -> Error "Unexpected token ) after expression." (* TODO: Line nr *)
  and unary () =
    match peek () with
    | Some (Token.Bang as t) | Some (Token.Minus as t) ->
        Result.(
          unary () >>= fun right ->
          Ok (Unary { operator = UnaryOperator.of_token t; right }))
    | _ -> primary ()
  and factor () = binary unary [ Token.Slash; Token.Star ]
  and term () = binary factor [ Token.Minus; Token.Plus ]
  and comparison () =
    binary term
      [ Token.Greater; Token.GreaterEqual; Token.Less; Token.LessEqual ]
  and equality () = binary comparison [ Token.BangEqual; Token.Equal ]
  and expression () = equality () in

  expression ()

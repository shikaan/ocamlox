open Base
open Expression
open Errors
open Result

let max_args = 255

let parse tokens =
  let pos = ref 0 in

  (* Should never return none - there is an EOF token *)
  let peek_exn () : Token.t = List.nth_exn tokens !pos in

  let invalid_expression got expected line =
    let got = Token.to_string got in
    Error (InvalidExpression { line; got; expected })
  in

  let invalid_declaration got expected line =
    let got = Token.to_string got in
    Error (InvalidDeclaration { line; got; expected })
  in

  let unterminated_statement got expected line =
    let got = Token.to_string got in
    Error (UnterminatedStatement { line; got; expected })
  in

  let expect_exn expected =
    match peek_exn () with
    | { node; line } as t when Token.equal node expected -> Int.incr pos; Ok t
    | { node; line } ->
        let expected' = Token.to_string expected in
        invalid_expression node expected' line
  in

  (* Parses a comma-separated list of return-type-of `item` until `delimiter` *)
  let list item delimiter =
    match peek_exn () with
    | { node } when Token.equal node delimiter -> Int.incr pos; Ok []
    | _ ->
        let rec loop args =
          item () >>= fun arg ->
          match peek_exn () with
          | { node = Token.Comma } when List.length args < max_args - 1 ->
              Int.incr pos;
              loop (arg :: args)
          | { node = Token.Comma; line } ->
              Error (Errors.TooManyArguments { line; max = max_args })
          | { node } when Token.equal node delimiter ->
              Int.incr pos;
              Ok (List.rev (arg :: args))
          | { node = k; line } ->
              invalid_expression k (Token.to_string delimiter ^ " or ,") line
        in
        loop []
  in

  let identifier () =
    match peek_exn () with
    | { node = Token.Identifier s } -> Int.incr pos; Ok s
    | { node; line } -> unterminated_statement node "identifier" line
  in

  let rec expression () =
    let rec primary () =
      match peek_exn () with
      | ({ node = Token.Number _ } as t)
      | ({ node = Token.String _ } as t)
      | ({ node = Token.True } as t)
      | ({ node = Token.False } as t)
      | ({ node = Token.Nil } as t) ->
          Int.incr pos;
          let value = Literal.of_token t in
          Ok (Located.create (Literal { value }) t.line)
      | { node = Token.Identifier name; line } ->
          Int.incr pos;
          Ok (Located.create (Variable { name }) line)
      | { node = Token.LeftParen; line } ->
          Int.incr pos;
          expression () >>= fun expr ->
          expect_exn Token.RightParen >>= fun _ ->
          Ok (Located.create (Grouping { expr }) line)
      | { node = k; line } -> invalid_expression k "literal" line
    and postfix () =
      primary () >>= fun callee ->
      let rec loop last =
        match peek_exn () with
        | { node = Token.LeftParen; line } ->
            Int.incr pos;
            list assignment Token.RightParen >>= fun args ->
            loop (Located.create (Call { callee = last; args }) line)
        | { node = Token.Record; line } ->
            Int.incr pos;
            list field Token.RightBrace >>= fun fields ->
            Ok (Located.create (CreateRecord { name = last; fields }) line)
        | { node = Token.With; line } -> (
            Int.incr pos;
            match peek_exn () with
            | { node = Token.Record } ->
                Int.incr pos;
                list field Token.RightBrace >>= fun fields ->
                Ok (Located.create (UpdateRecord { from = last; fields }) line)
            | { node = k; line } -> invalid_expression k "#{" line)
        | { node = Token.Dot; line } -> (
            Int.incr pos;
            match peek_exn () with
            | { node = Token.Identifier field; line } ->
                Int.incr pos;
                loop
                  (Located.create (AccessRecord { record = last; field }) line)
            | { node = k; line } -> invalid_expression k "identifier" line)
        | _ -> Ok last
      in
      loop callee
    and field () =
      match peek_exn () with
      | { node = Token.Identifier ident; line } ->
          Int.incr pos;
          expect_exn Token.Colon >>= fun _ ->
          assignment () >>= fun value -> Ok (ident, value)
      | { line } -> Error (InvalidField { line })
    and unary () =
      match peek_exn () with
      | ({ node = Token.Bang } as t) | ({ node = Token.Minus } as t) ->
          Int.incr pos;
          unary () >>= fun right ->
          let operator = UnaryOperator.of_token t in
          Ok (Located.create (Unary { operator; right }) t.line)
      | _ -> postfix ()
    and binary inner tokens =
      let cmp (t : Token.t) = List.mem tokens t.node ~equal:Token.equal in
      let rec loop left =
        match peek_exn () with
        | tok when cmp tok ->
            let line = tok.line in
            Int.incr pos;
            inner () >>= fun right ->
            let operator = BinaryOperator.of_token tok in
            loop (Located.create (Binary { left; operator; right }) line)
        | _ -> Ok left
      in
      inner () >>= loop
    and factor () = binary unary Token.[ Slash; Star ]
    and term () = binary factor Token.[ Minus; Plus ]
    and comparison () =
      binary term Token.[ Greater; GreaterEqual; Less; LessEqual ]
    and equality () = binary comparison Token.[ BangEqual; EqualEqual ]
    and range () = binary equality Token.[ Range ]
    and ternary () =
      range () >>= fun left ->
      match peek_exn () with
      | { node = Token.QuestionMark; line } ->
          Int.incr pos;
          ternary () >>= fun mid ->
          expect_exn Token.Colon >>= fun _ ->
          ternary () >>= fun right ->
          Ok (Located.create (Ternary { left; mid; right }) line)
      | _ -> Ok left
    and logic_and () =
      ternary () >>= fun left ->
      match peek_exn () with
      | { node = Token.And; line } ->
          Int.incr pos;
          ternary () >>= fun right ->
          let operator = LogicalOperator.And in
          Ok
            (Located.create (Expression.Logical { left; operator; right }) line)
      | _ -> Ok left
    and logic_or () =
      logic_and () >>= fun left ->
      match peek_exn () with
      | { node = Token.Or; line } ->
          Int.incr pos;
          logic_and () >>= fun right ->
          let operator = LogicalOperator.Or in
          Ok
            (Located.create (Expression.Logical { left; operator; right }) line)
      | _ -> Ok left
    and assignment () =
      logic_or () >>= fun expr ->
      match peek_exn () with
      | { node = Token.Equal; line } -> (
          Int.incr pos;
          assignment () >>= fun value ->
          match expr with
          | { node = Expression.Variable { name } } ->
              Ok (Located.create (Expression.Assignment { name; value }) line)
          | _ -> Error (InvalidAssignment { line }))
      | _ -> Ok expr
    and comma () = binary assignment Token.[ Comma ] in

    comma ()
  in

  let rec declaration () =
    let nil line = Located.create (Literal { value = Literal.Nil }) line in
    let block () =
      let rec loop statements =
        match peek_exn () with
        | { node = Token.RightBrace } ->
            Int.incr pos;
            Ok (List.rev statements)
        | { node = n; line } -> (
            declaration () >>= function
            | Some statement -> loop (statement :: statements)
            | None -> unterminated_statement n "}" line)
      in
      loop []
    in
    let statement () =
      let stmt fn =
        match peek_exn () with
        | { node = Token.EOF } -> Ok None
        | _ -> (
            expression () >>= fun value ->
            match peek_exn () with
            | { node = Token.Semicolon } ->
                Int.incr pos;
                Ok (Some (fn value))
            | { node; line } -> unterminated_statement node ";" line)
      in

      let _print () =
        Int.incr pos;
        stmt (fun v -> Statement.Print v)
      in

      let _return () =
        Int.incr pos;
        match peek_exn () with
        | { node = Token.Semicolon } ->
            Int.incr pos; Ok (Some (Statement.Return None))
        | _ -> stmt (fun v -> Statement.Return (Some v))
      in

      let _block () =
        Int.incr pos;
        block () >>= fun block -> Ok (Some (Statement.Block block))
      in

      let _if () =
        Int.incr pos;
        expression () >>= fun condition ->
        match peek_exn () with
        | { node = Token.LeftBrace } -> (
            Int.incr pos;
            block () >>= fun then_branch ->
            match peek_exn () with
            | { node = Token.Else } ->
                Int.incr pos;
                expect_exn Token.LeftBrace >>= fun _ ->
                block () >>= fun else_branch' ->
                let else_branch = Some else_branch' in
                Ok (Some (Statement.If { condition; then_branch; else_branch }))
            | _ ->
                let else_branch = None in
                Ok (Some (Statement.If { condition; then_branch; else_branch }))
            )
        | { node; line } -> unterminated_statement node "{" line
      in

      let _for () =
        Int.incr pos;
        match peek_exn () with
        | { node = Token.Var } -> (
            Int.incr pos;
            match peek_exn () with
            | { node = Token.Identifier var } -> (
                Int.incr pos;
                expect_exn Token.In >>= fun _ ->
                (* TODO: this was range instead of expression, check *)
                expression () >>= fun range ->
                match peek_exn () with
                | { node = Token.LeftBrace } ->
                    Int.incr pos;
                    block () >>= fun body ->
                    Ok (Some (Statement.ForRange { var; range; body }))
                | { node; line } -> unterminated_statement node "{" line)
            | { node; line } -> unterminated_statement node "variable" line)
        | _ -> (
            expression () >>= fun condition ->
            match peek_exn () with
            | { node = Token.LeftBrace } ->
                Int.incr pos;
                block () >>= fun body ->
                Ok (Some (Statement.For { condition; body }))
            | { node; line } -> unterminated_statement node "{" line)
      in

      match peek_exn () with
      | { node = Token.Print } -> _print ()
      | { node = Token.Return } -> _return ()
      | { node = Token.If } -> _if ()
      | { node = Token.For } -> _for ()
      | { node = Token.LeftBrace } -> _block ()
      | _ -> stmt (fun v -> Statement.Expression v)
    in
    let var line =
      Int.incr pos;
      match peek_exn () with
      | { node = Token.Identifier name } -> (
          Int.incr pos;
          match peek_exn () with
          | { node = Token.Equal } ->
              Int.incr pos;
              expression () >>= fun value ->
              expect_exn Token.Semicolon >>= fun _ ->
              Ok (Some (Statement.Var { name; value }))
          | _ ->
              expect_exn Token.Semicolon >>= fun _ ->
              Ok (Some (Statement.Var { name; value = nil line })))
      | { node = k; line } -> invalid_declaration k "identifier" line
    in
    let fn line =
      Int.incr pos;
      match peek_exn () with
      | { node = Token.Identifier name } ->
          Int.incr pos;
          expect_exn Token.LeftParen >>= fun _ ->
          list identifier Token.RightParen >>= fun params ->
          expect_exn Token.LeftBrace >>= fun _ ->
          block () >>= fun body ->
          Ok (Some (Statement.Function { name; params; body }))
      | { node = k; line } -> invalid_declaration k "identifier" line
    in
    let struc line =
      Int.incr pos;
      match peek_exn () with
      | { node = Token.Identifier name } ->
          Int.incr pos;
          expect_exn Token.LeftBrace >>= fun _ ->
          list identifier Token.RightBrace >>= fun fields ->
          Ok (Some (Statement.Struct { name; fields }))
      | { node = k; line } -> invalid_declaration k "identifier" line
    in

    match peek_exn () with
    | { node = Token.Var; line } -> var line
    | { node = Token.Fun; line } -> fn line
    | { node = Token.Struct; line } -> struc line
    | _ -> statement ()
  in

  let rec loop statements =
    declaration () >>= function
    | None -> Ok (List.rev statements)
    | Some statement -> loop (statement :: statements)
  in

  loop []

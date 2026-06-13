open Base
open Expression
open Control

let rec interpret (env : Environment.t) (expr : Expression.t) =
  let unary operator right line =
    interpret env right >>= fun right' ->
    match operator with
    | UnaryOperator.Bang ->
        let banged = not (Value.is_truthy right') in
        Normal (Value.Boolean banged)
    | UnaryOperator.Minus -> (
        match right' with
        | Value.Number n -> Normal (Value.Number (-.n))
        | _ -> Throw (Errors.UnexpectedType { operator = "-"; line }))
  in

  let binary operator left right line =
    let cmp a b fn operator =
      Value.(
        match (a, b) with
        | Number a, Number b -> Normal (Boolean (fn a b))
        | _ -> Throw (Errors.UnexpectedType { operator; line }))
    in
    let math a b fn operator =
      Value.(
        match (a, b) with
        | Number a, Number b -> Normal (Number (fn a b))
        | _ -> Throw (Errors.UnexpectedType { operator; line }))
    in
    interpret env left >>= fun left' ->
    interpret env right >>= fun right' ->
    match operator with
    | BinaryOperator.EqualEqual ->
        Normal (Value.Boolean (Value.is_equal left' right'))
    | BinaryOperator.BangEqual ->
        Normal (Value.Boolean (not (Value.is_equal left' right')))
    | BinaryOperator.Comma -> Normal right'
    | BinaryOperator.Greater -> cmp left' right' Float.( > ) ">"
    | BinaryOperator.GreaterEqual -> cmp left' right' Float.( >= ) ">="
    | BinaryOperator.Less -> cmp left' right' Float.( < ) "<"
    | BinaryOperator.LessEqual -> cmp left' right' Float.( <= ) "<="
    | BinaryOperator.Plus -> (
        Value.(
          match (left', right') with
          | Number a, Number b -> Normal (Number (a +. b))
          | String a, String b -> Normal (String (a ^ b))
          | _ -> Throw (Errors.UnexpectedType { operator = "+"; line })))
    | BinaryOperator.Minus -> math left' right' Float.( - ) "-"
    | BinaryOperator.Star -> math left' right' Float.( * ) "*"
    | BinaryOperator.Slash -> math left' right' Float.( / ) "/"
    | BinaryOperator.Range -> (
        let operator = BinaryOperator.to_string BinaryOperator.Range in
        Value.(
          match (left', right') with
          | Number a, Number b -> Normal (Range (a, b))
          | _ -> Throw (Errors.UnexpectedType { operator; line })))
  in

  let ternary left mid right =
    interpret env left >>= fun left' ->
    if Value.is_truthy left' then interpret env mid else interpret env right
  in

  let logical operator left right line =
    interpret env left >>= fun left' ->
    match operator with
    | LogicalOperator.And when not (Value.is_truthy left') ->
        Normal (Value.Boolean false)
    | LogicalOperator.Or when Value.is_truthy left' ->
        Normal (Value.Boolean true)
    | _ ->
        interpret env right >>= fun right' ->
        Normal (Value.Boolean (Value.is_truthy right'))
  in

  let assignment env name value =
    interpret env value >>= fun value' ->
    Environment.assign env name value' value.line |> of_result >>= fun _ ->
    Normal value'
  in

  match expr.node with
  | Expression.Literal { value } -> Normal (Value.of_literal value)
  | Expression.Grouping { expr } -> interpret env expr
  | Expression.Unary { operator; right } -> unary operator right expr.line
  | Expression.Ternary { left; mid; right } -> ternary left mid right
  | Expression.Assignment { name; value } -> assignment env name value
  | Expression.Variable { name } ->
      Environment.get env name expr.line |> Control.of_result
  | Expression.Binary { operator; left; right } ->
      binary operator left right expr.line
  | Expression.Logical { operator; left; right } ->
      logical operator left right expr.line
  | Expression.Call { callee; args } -> (
      let line = expr.line in
      interpret env callee >>= function
      | Value.Function { arity; fn } ->
          let nargs = List.length args in
          if nargs <> arity then
            Throw (Errors.InvalidArity { expected = arity; got = nargs; line })
          else
            Control.traverse (interpret env) args
            >>= fn |> Control.handle_return
      | _ -> Throw (Errors.NotCallable { line }))

let rec execute env statements =
  (* Stdlib.print_endline
    (List.map statements ~f:(fun s -> "~ " ^ Statement.to_string s)
    |> String.concat_lines); *)
  let rec execute_one env = function
    | Statement.Print expr ->
        interpret env expr >>= fun value ->
        Stdlib.print_endline (Value.to_string value);
        Normal Value.Nil
    | Statement.Expression expr -> interpret env expr
    | Statement.Var { name; value } ->
        interpret env value >>= fun value' ->
        Environment.set env name value';
        Normal Value.Nil
    | Statement.Block statements' ->
        let inner = Environment.create ~parent:env () in
        execute inner statements' >>= fun _ -> Normal Value.Nil
    | Statement.If { condition; then_branch; else_branch } -> (
        interpret env condition >>= fun cond ->
        if Value.is_truthy cond then
          execute_one env (Statement.Block then_branch)
        else
          match else_branch with
          | Some statement -> execute_one env (Statement.Block statement)
          | None -> Normal Value.Nil)
    | Statement.For { condition; body } ->
        let rec loop () =
          interpret env condition >>= fun cond ->
          if Value.is_truthy cond then
            execute_one env (Statement.Block body) >>= fun _ -> loop ()
          else Normal Value.Nil
        in
        loop ()
    | Statement.ForRange { var; range; body } -> (
        let inner = Environment.create ~parent:env () in
        interpret inner range >>= fun value ->
        match Value.to_range value with
        | Some (a, b) ->
            let step = if Float.(a <= b) then 1. else -1. in
            let continue i =
              if Float.(a <= b) then Float.(i <= b) else Float.(i >= b)
            in
            let rec loop i =
              if not (continue i) then Normal Value.Nil
              else begin
                Environment.set inner var (Value.Number i);
                execute_one inner (Statement.Block body) >>= fun _ ->
                loop Float.(i + step)
              end
            in
            loop a
        | None ->
            Throw (Errors.UnexpectedType { operator = ".."; line = range.line })
        )
    | Statement.Function { name; params; body } ->
        let fn =
         fun args ->
          let inner = Environment.create ~parent:env () in
          (* using _exn because invocation does the length check *)
          List.iter2_exn params args ~f:(fun name value ->
              Environment.set inner name value);
          execute_one inner (Statement.Block body)
        in
        let value = Value.Function { arity = List.length params; fn } in
        Environment.set env name value;
        Normal Value.Nil
    | Statement.Return (Some v) -> interpret env v >>= fun w -> Return w
    | Statement.Return None -> Return Value.Nil
  in
  traverse (execute_one env) statements

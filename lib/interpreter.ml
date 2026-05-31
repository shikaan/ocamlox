open Base
open Result

let rec interpret (expr : Expression.t) env =
  let unary operator right line =
    Result.(
      interpret right env >>= fun right' ->
      match operator with
      | Expression.UnaryOperator.Bang ->
          let banged = not (Value.is_truthy right') in
          Ok (Value.Boolean banged)
      | Expression.UnaryOperator.Minus -> (
          match right' with
          | Value.Number n -> Ok (Value.Number (-.n))
          | _ -> Error (Errors.UnexpectedType { operator = "-"; line })))
  in

  let binary operator left right line =
    let cmp a b fn operator =
      Value.(
        match (a, b) with
        | Number a, Number b -> Ok (Boolean (fn a b))
        | _ -> Error (Errors.UnexpectedType { operator; line }))
    in
    let math a b fn operator =
      Value.(
        match (a, b) with
        | Number a, Number b -> Ok (Number (fn a b))
        | _ -> Error (Errors.UnexpectedType { operator; line }))
    in
    Result.(
      interpret left env >>= fun left' ->
      interpret right env >>= fun right' ->
      match operator with
      | Expression.BinaryOperator.EqualEqual ->
          Ok (Value.Boolean (Value.is_equal left' right'))
      | Expression.BinaryOperator.BangEqual ->
          Ok (Value.Boolean (not (Value.is_equal left' right')))
      | Expression.BinaryOperator.Comma -> Ok right'
      | Expression.BinaryOperator.Greater -> cmp left' right' Float.( > ) ">"
      | Expression.BinaryOperator.GreaterEqual ->
          cmp left' right' Float.( >= ) ">="
      | Expression.BinaryOperator.Less -> cmp left' right' Float.( < ) "<"
      | Expression.BinaryOperator.LessEqual ->
          cmp left' right' Float.( <= ) "<="
      | Expression.BinaryOperator.Plus -> (
          Value.(
            match (left', right') with
            | Number a, Number b -> Ok (Number (a +. b))
            | String a, String b -> Ok (String (a ^ b))
            | _ -> Error (Errors.UnexpectedType { operator = "+"; line })))
      | Expression.BinaryOperator.Minus -> math left' right' Float.( - ) "-"
      | Expression.BinaryOperator.Star -> math left' right' Float.( * ) "*"
      | Expression.BinaryOperator.Slash -> math left' right' Float.( / ) "/")
  in

  let ternary left mid right =
    Result.(
      interpret left env >>= fun left' ->
      if Value.is_truthy left' then interpret mid env else interpret right env)
  in

  match expr.node with
  | Expression.Literal { value } -> Ok (Value.of_literal value)
  | Expression.Grouping { expr } -> interpret expr env
  | Expression.Unary { operator; right } -> unary operator right expr.line
  | Expression.Ternary { left; mid; right } -> ternary left mid right
  | Expression.Assignment { name; value } ->
      interpret value env >>= fun value' ->
      Environment.assign env name value' value.line >>= fun () -> Ok value'
  | Expression.Variable { name } -> Environment.get env name expr.line
  | Expression.Binary { operator; left; right } ->
      binary operator left right expr.line

let rec execute env statements =
  let rec execute_one = function
    | Statement.Print expr ->
        interpret expr env >>= fun value ->
        Stdlib.print_endline (Value.to_string value);
        Ok Value.Nil
    | Statement.Expression expr -> interpret expr env
    | Statement.Var (name, expr) ->
        interpret expr env >>= fun value ->
        Environment.set env name value;
        Ok Value.Nil
    | Statement.Block statements' ->
        let inner = Environment.create ~parent:env () in
        execute inner statements' >>= fun _ -> Ok Value.Nil
    | Statement.If { condition; then_branch; else_branch } -> (
        interpret condition env >>= fun cond ->
        if Value.is_truthy cond then execute_one then_branch
        else
          match else_branch with
          | Some statement -> execute_one statement
          | None -> Ok Value.Nil)
  in
  List.map statements ~f:execute_one |> Result.all

open Base
open Expression
open Control

let rec execute environment lineage statements =
  let rec lookup environment name (expression : Expression.expr Located.t) =
    match Lineage.get_by_expression lineage expression with
    | None -> Error (Errors.UndefinedVariable { name; line = expression.line })
    | Some distance ->
        Environment.get_at environment name distance expression.line
  in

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
          Normal (Value.Boolean (Value.equal left' right'))
      | BinaryOperator.BangEqual ->
          Normal (Value.Boolean (not (Value.equal left' right')))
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
      (match Lineage.get_by_expression lineage expr with
        | None -> Error (Errors.UndefinedVariable { name; line = value.line })
        | Some distance ->
            Environment.assign_at env name value' distance value.line)
      |> of_result
      >>= fun _ -> Normal value'
    in

    match expr.node with
    | Literal { value } -> Normal (Value.of_literal value)
    | Grouping { expr } -> interpret env expr
    | Unary { operator; right } -> unary operator right expr.line
    | Ternary { left; mid; right } -> ternary left mid right
    | Assignment { name; value } -> assignment env name value
    | Variable { name } -> lookup env name expr |> Control.of_result
    | Binary { operator; left; right } -> binary operator left right expr.line
    | Logical { operator; left; right } -> logical operator left right expr.line
    | Call { callee; args } -> (
        let line = expr.line in
        interpret env callee >>= function
        | Value.Function { arity; fn } ->
            let nargs = List.length args in
            if nargs <> arity then
              Throw
                (Errors.InvalidArity { expected = arity; got = nargs; line })
            else
              Control.traverse (interpret env) args
              >>= fn |> Control.handle_return
        | _ -> Throw (Errors.NotCallable { line }))
    | CreateRecord { name; fields } -> (
        let line = expr.line in
        interpret env name >>= function
        | Value.Struct { fields = sfields } -> (
            Control.traverse
              (fun (k, e) -> interpret env e >>= fun v -> Normal (k, v))
              fields
            >>= fun entries ->
            match Hashtbl.of_alist (module String) entries with
            | `Duplicate_key _ -> Throw (Errors.InvalidRecord { line })
            | `Ok record ->
                let sort = List.sort ~compare:String.compare in
                if
                  List.equal String.equal (sort sfields)
                    (sort (Hashtbl.keys record))
                then Normal (Value.Record record)
                else Throw (Errors.InvalidRecord { line }))
        | _ -> Throw (Errors.NotStruct { line }))
    | AccessRecord { record; field } -> (
        let line = expr.line in
        interpret env record >>= function
        | Value.Record fields ->
            Normal (Option.value (Hashtbl.find fields field) ~default:Value.Nil)
        | _ -> Throw (Errors.NotRecord { line }))
    | UpdateRecord { from; fields } -> (
        let line = expr.line in
        interpret env from >>= function
        | Value.Record record_fields ->
            Control.traverse
              (fun (k, e) -> interpret env e >>= fun v -> Normal (k, v))
              fields
            >>= fun entries ->
            let update_keys =
              Set.of_list (module String) (List.map entries ~f:fst)
            in
            let record_keys =
              Set.of_list (module String) (Hashtbl.keys record_fields)
            in
            if not (Set.is_subset update_keys ~of_:record_keys) then
              Throw
                (Errors.NotSubrecord
                   { line; record = Expression.to_string from })
            else
              let merged = Hashtbl.copy record_fields in
              List.iter entries ~f:(fun (k, v) ->
                  Hashtbl.set merged ~key:k ~data:v);
              Normal (Value.Record merged)
        | _ -> Throw (Errors.NotRecord { line }))
  in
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
        execute inner lineage statements' >>= fun _ -> Normal Value.Nil
    | Statement.If { condition; then_branch; else_branch } -> (
        let inner = Environment.create ~parent:env () in
        interpret inner condition >>= fun cond ->
        if Value.is_truthy cond then
          execute inner lineage then_branch >>= fun _ -> Normal Value.Nil
        else
          match else_branch with
          | Some statement ->
              execute inner lineage statement >>= fun _ -> Normal Value.Nil
          | None -> Normal Value.Nil)
    | Statement.For { condition; body } ->
        let inner = Environment.create ~parent:env () in
        let rec loop () =
          interpret inner condition >>= fun cond ->
          if Value.is_truthy cond then
            execute inner lineage body >>= fun _ -> loop ()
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
                execute inner lineage body >>= fun _ -> loop Float.(i + step)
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
          execute inner lineage body
        in
        let value = Value.Function { arity = List.length params; fn } in
        Environment.set env name value;
        Normal Value.Nil
    | Statement.Return (Some v) -> interpret env v >>= fun w -> Return w
    | Statement.Return None -> Return Value.Nil
    | Statement.Struct { name; fields } ->
        let value = Value.Struct { name; fields } in
        Environment.set env name value;
        Normal Value.Nil
  in
  Control.iter_last Value.Nil (execute_one environment) statements

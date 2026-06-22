open Base
open Result

module Scope = struct
  type t = (string, bool) Hashtbl.t

  let create () = Hashtbl.create (module String)
  let set (s : t) key data = Hashtbl.set s ~key ~data
  let get (s : t) key = Hashtbl.find s key
  let start scopes = Stack.push scopes (create ())
  let finish scopes = ignore (Stack.pop scopes)
end

let resolve stmts lineage scopes =
  let resolve_local line (expression : Expression.expr Located.t) name =
    Stack.to_list scopes
    |> List.findi ~f:(fun _ scope -> Option.is_some (Scope.get scope name))
    |> Option.iter ~f:(fun (i, _) -> Lineage.set lineage expression.id i);
    Ok ()
  in

  let declare ?(resolved = false) name =
    let scope = Stack.top_exn scopes in
    Scope.set scope name resolved
  in
  let define = declare ~resolved:true in

  let rec expression e =
    Located.(
      match e with
      | { node = Expression.Variable { name }; line } -> (
          let last = Stack.top_exn scopes in
          match Scope.get last name with
          | None | Some true -> resolve_local e.line e name
          | Some false -> Error (Errors.RecursiveInitialization { line }))
      | { node = Expression.Assignment { name; value } } ->
          expression value >>= fun _ -> resolve_local e.line e name
      | { node = Expression.Binary { left; right } }
      | { node = Expression.Logical { left; right } } ->
          expression left >>= fun _ -> expression right
      | { node = Expression.Call { callee; args } } ->
          expression callee >>= fun _ ->
          List.fold_result args ~init:() ~f:(fun _ a -> expression a)
      | { node = Expression.Grouping { expr } }
      | { node = Expression.Unary { right = expr } }
      | { node = Expression.AccessRecord { record = expr } } ->
          expression expr
      | { node = Expression.Literal _ } -> Ok ()
      | { node = Expression.Ternary { left; mid; right } } ->
          expression left >>= fun _ ->
          expression mid >>= fun _ -> expression right
      | { node = Expression.CreateRecord { name; fields }; line }
      | { node = Expression.UpdateRecord { from = name; fields }; line } ->
          expression name >>= fun _ ->
          List.fold_result fields ~init:() ~f:(fun _ (_, a) -> expression a))
  in

  let rec statement = function
    | Statement.Block stmts -> block stmts
    | Statement.Var { name; value } -> var name value
    | Statement.Function { name; params; body } -> _function name params body
    | Statement.Expression e | Statement.Print e -> expression e
    | Statement.Return e -> Option.value_map e ~default:(Ok ()) ~f:expression
    | Statement.If { condition; then_branch; else_branch } ->
        _if condition then_branch else_branch
    | Statement.For { condition; body } -> _for condition body
    | Statement.ForRange { var; body } -> _for_range var body
    | Statement.Struct { name; fields } -> _struct name fields
  and statements = function
    | [] -> Ok ()
    | head :: rest -> statement head >>= fun _ -> statements rest
  and block stmts =
    Scope.start scopes;
    statements stmts >>= fun _ -> Ok (Scope.finish scopes)
  and var name value =
    declare name;
    expression value >>= fun _ -> define name; Ok ()
  and _function name params body =
    declare name;
    define name;
    Scope.start scopes;
    List.iter params ~f:(fun p -> declare p; define p);
    statements body >>= fun _ -> Ok (Scope.finish scopes)
  and _if condition then_branch else_branch =
    Scope.start scopes;
    expression condition >>= fun _ ->
    statements then_branch >>= fun _ ->
    Option.value_map else_branch ~default:(Ok ()) ~f:statements >>= fun _ ->
    Ok (Scope.finish scopes)
  and _for condition body =
    Scope.start scopes;
    expression condition >>= fun _ ->
    statements body >>= fun _ -> Ok (Scope.finish scopes)
  and _for_range var body =
    Scope.start scopes;
    declare var;
    define var;
    statements body >>= fun _ -> Ok (Scope.finish scopes)
  and _struct name fields =
    declare name;
    Ok (define name)
  in

  let builtin name = declare name; define name in

  builtin "clock";
  statements stmts >>= fun _ -> Ok ()

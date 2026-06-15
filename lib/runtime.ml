open Base

type t = {
  global : Environment.t;
  lineage : Lineage.t;
  scopes : Resolver.Scope.t Stack.t;
}

let create () =
  let scopes = Stack.create () in
  Resolver.Scope.start scopes;
  { global = Environment.global (); lineage = Lineage.create (); scopes }

let run t src =
  Result.(
    Scanner.scan src >>= Parser.parse >>= fun statements ->
    Resolver.resolve statements t.lineage t.scopes >>= fun _ ->
    Interpreter.execute t.global t.lineage statements |> Control.to_result)

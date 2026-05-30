open Base
open Option

type t = (string, Value.t) Hashtbl.t

let create () : t = Hashtbl.create (module String)

let set (env: t) name value =
  Hashtbl.set env ~key:name ~data:value

let assign (env:t) name value line =
  match (Hashtbl.find env name) with
  | None -> 
      Error (Errors.UndefinedVariable {name; line})
  | Some _ -> Ok (set env name value)

let get (env: t) name line =
  match (Hashtbl.find env name) with
  | Some value -> Ok value
  | None -> Error (Errors.UndefinedVariable {name; line})

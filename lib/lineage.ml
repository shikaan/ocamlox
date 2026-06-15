open Base

type t = (int, int) Hashtbl.t

let create () = Hashtbl.create (module Int)
let set (l : t) key value = Hashtbl.set l ~key ~data:value

let get_by_expression (l : t) (key : Expression.expr Located.t) =
  Hashtbl.find l key.id

let to_string (l : t) =
  Hashtbl.fold ~init:"" l ~f:(fun ~key ~data acc ->
      acc ^ " - " ^ Int.to_string key ^ ": " ^ Int.to_string data ^ "\n")

open Base
open Option

type t = { parent : t option; this : (string, Value.t) Hashtbl.t }

let create ?parent () : t = { this = Hashtbl.create (module String); parent }
let set (env : t) name value = Hashtbl.set env.this ~key:name ~data:value

let to_string (env : t) =
  let to_sting_one l =
    Hashtbl.fold ~init:"" l ~f:(fun ~key ~data acc ->
        acc ^ " - " ^ key ^ ": " ^ Value.to_string data ^ "\n")
  in
  let rec loop e =
    to_sting_one e.this ^ "---\n"
    ^ match e.parent with None -> "" | Some s -> loop s
  in
  loop env

let rec ancestor env depth =
  if depth = 0 then Some env
  else Option.bind ~f:(fun parent -> ancestor parent (depth - 1)) env.parent

let rec get_at (env : t) name depth line =
  match ancestor env depth with
  | None -> Error (Errors.UndefinedVariable { name; line })
  | Some ancestor -> (
      match Hashtbl.find ancestor.this name with
      | None -> Error (Errors.UndefinedVariable { name; line })
      | Some value -> Ok value)

let rec assign_at (env : t) name value depth line =
  match ancestor env depth with
  | None -> Error (Errors.UndefinedVariable { name; line })
  | Some ancestor -> Ok (set ancestor name value)

let init (env : t) =
  set env "clock" Builtin.clock;
  env

let global () = init (create ())

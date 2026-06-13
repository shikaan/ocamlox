open Base
open Ocamlox

let err ?status fmt =
  let status = Option.value status ~default:1 in
  Printf.ksprintf
    (fun s ->
      Stdio.eprintf "error: %s\n" s;
      Stdlib.exit status)
    fmt

(* A top-level [return] yields its single value as the result list. *)
let exec_to_result = function
  | Control.Normal v -> Ok v
  | Control.Return v -> Ok [ v ]
  | Control.Throw e -> Error e

let exec path =
  let env = Environment.global () in
  let run src =
    match
      Result.(
        Scanner.scan src >>= Parser.parse >>= fun s ->
        Interpreter.execute env s |> exec_to_result)
    with
    | Error e -> Stdio.prerr_endline (Errors.to_string e src)
    | _ -> ()
  in
  let valid_file = Stdlib.Sys.(file_exists path && is_regular_file path) in
  if not valid_file then err "'%s' does not exists or is not a valid file" path
  else
    In_channel.with_open_text path (fun in_channel ->
        In_channel.input_all in_channel |> run)

let repl () =
  LNoise.catch_break false;
  let env = Environment.global () in
  let continue = ref true in
  while !continue do
    match LNoise.linenoise "> " with
    | None -> continue := false
    | Some line ->
        ignore (LNoise.history_add line);
        let response =
          match
            Result.(
              ( Scanner.scan line >>= Parser.parse >>= fun s ->
                Interpreter.execute env s |> exec_to_result )
              >>= fun values -> Ok (List.last_exn values))
          with
          | Error e -> "Error: " ^ Errors.to_string e line
          | Ok value -> "~> " ^ Value.to_string value
        in
        Stdio.print_endline response
  done

let () =
  let argv = Sys.get_argv () in
  match Array.length argv with
  | 2 -> exec (Array.get argv 1)
  | 1 -> repl ()
  | _ -> err ~status:64 "usage: mlox [script]"

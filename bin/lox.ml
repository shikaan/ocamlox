open Base
open Ocamlox

let err ?status fmt =
  let status = Option.value status ~default:1 in
  Printf.ksprintf
    (fun s ->
      Stdio.eprintf "error: %s\n" s;
      Stdlib.exit status)
    fmt

let exec path =
  let valid_file = Stdlib.Sys.(file_exists path && is_regular_file path) in
  if not valid_file then err "'%s' does not exists or is not a valid file" path;
  let runtime = Runtime.create () in
  In_channel.with_open_text path (fun in_channel ->
      let src = In_channel.input_all in_channel in
      match Runtime.run runtime src with
      | Error e -> Stdio.prerr_endline (Errors.to_string e src)
      | Ok _ -> ())

let repl () =
  LNoise.catch_break false;
  let runtime = Runtime.create () in
  let continue = ref true in
  while !continue do
    match LNoise.linenoise "> " with
    | None -> continue := false
    | Some line ->
        ignore (LNoise.history_add line);
        let response =
          match Runtime.run runtime line with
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

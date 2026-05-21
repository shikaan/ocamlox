open Base
open Ocamlox

let run source =
  let tokens = Scanner.scan source in
  let line =
    match tokens with
    | Error e -> "Error: " ^ Errors.to_string e source
    | Ok tok ->
        "~> "
        ^ List.fold_left tok ~init:"[" ~f:(fun acc i ->
            acc ^ TokenType.to_string i ^ ", ")
        ^ "]"
  in
  Stdio.printf "%s\n" line

let err ?status fmt =
  let status = Option.value status ~default:1 in
  Printf.ksprintf
    (fun s ->
      Stdio.eprintf "error: %s\n" s;
      Stdlib.exit status)
    fmt

let exec path =
  let valid_file = Stdlib.Sys.(file_exists path && is_regular_file path) in
  if not valid_file then err "'%s' does not exists or is not a valid file" path
  else
    In_channel.with_open_text path (fun in_channel ->
        In_channel.input_all in_channel |> run)

let repl () =
  let continue = ref true in
  while !continue do
    Stdio.printf "> %!";
    match In_channel.input_line Stdio.stdin with
    | None -> continue := false
    | Some line -> run line
  done

let () =
  let argv = Sys.get_argv () in
  match Array.length argv with
  | 2 -> exec (Array.get argv 1)
  | 1 -> repl ()
  | _ -> err ~status:64 "usage: mlox [script]"

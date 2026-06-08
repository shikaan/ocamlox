open Base
open Ocamlox
open Result

let err ?status fmt =
  let status = Option.value status ~default:1 in
  Printf.ksprintf
    (fun s ->
      Stdio.eprintf "error: %s\n" s;
      Stdlib.exit status)
    fmt

let fmt path =
  let fmt' stmts =
    Ok
      (List.iter stmts ~f:(fun s ->
           Stdlib.print_endline (Statement.to_string s)))
  in
  let run src =
    match Scanner.scan src >>= Parser.parse >>= fmt' with
    | Error e -> Stdio.prerr_endline (Errors.to_string e src)
    | _ -> ()
  in
  let valid_file = Stdlib.Sys.(file_exists path && is_regular_file path) in
  if not valid_file then err "'%s' does not exists or is not a valid file" path
  else
    In_channel.with_open_text path (fun in_channel ->
        In_channel.input_all in_channel |> run)

let () =
  let argv = Sys.get_argv () in
  match Array.length argv with
  | 2 -> fmt (Array.get argv 1)
  | _ -> err ~status:64 "usage: fmt [script]"

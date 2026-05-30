open OUnit2
open Ocamlox

let ( >>= ) = Result.bind

let run src =
  let env = Environment.create () in
  Scanner.scan src >>= Parser.parse >>= Interpreter.execute env

let join_values values =
  String.concat ", " (List.map Value.to_string values)

let assert_values src expected =
  let printer = function
    | Ok values -> join_values values
    | Error e -> Errors.to_string e src
  in
  assert_equal ~printer (Ok expected) (run src)

let assert_error src expected =
  let printer = function
    | Ok values -> join_values values
    | Error e -> Errors.to_string e src
  in
  assert_equal ~printer (Error expected) (run src)

let variables =
  "variables"
  >::: [
         ( "declare and read number" >:: fun _ ->
           assert_values "var x = 1; x;" [ Value.Nil; Value.Number 1.0 ] );
         ( "declare and read string" >:: fun _ ->
           assert_values "var s = \"hi\"; s;"
             [ Value.Nil; Value.String "hi" ] );
         ( "declare and read bool" >:: fun _ ->
           assert_values "var b = true; b;" [ Value.Nil; Value.Boolean true ] );
         ( "declare without initializer defaults to nil" >:: fun _ ->
           assert_values "var x; x;" [ Value.Nil; Value.Nil ] );
         ( "declare multiple and read" >:: fun _ ->
           assert_values "var a = 1; var b = 2; a;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "use variable in expression" >:: fun _ ->
           assert_values "var x = 3; x + 1;"
             [ Value.Nil; Value.Number 4.0 ] );
         ( "use variable in print" >:: fun _ ->
           assert_values "var x = 42; print x;" [ Value.Nil; Value.Nil ] );
         ( "undefined variable returns error" >:: fun _ ->
           assert_error "x;" (Errors.UndefinedVariable { name = "x"; line = 1 }) );
         ( "undefined variable in expression returns error" >:: fun _ ->
           assert_error "1 + x;"
             (Errors.UndefinedVariable { name = "x"; line = 1 }) );
       ]

let () = run_test_tt_main (test_list [ variables ])

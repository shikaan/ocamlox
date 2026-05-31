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

let assignment =
  "assignment"
  >::: [
         ( "reassign variable" >:: fun _ ->
           assert_values "var x = 1; x = 2; x;"
             [ Value.Nil; Value.Number 2.0; Value.Number 2.0 ] );
         ( "assignment is an expression returning the assigned value" >:: fun _ ->
           assert_values "var x = 1; x = 2;"
             [ Value.Nil; Value.Number 2.0 ] );
         ( "self-referential assignment" >:: fun _ ->
           assert_values "var x = 1; x = x + 1; x;"
             [ Value.Nil; Value.Number 2.0; Value.Number 2.0 ] );
         ( "assign to undefined variable returns error" >:: fun _ ->
           assert_error "x = 1;"
             (Errors.UndefinedVariable { name = "x"; line = 1 }) );
       ]

let blocks =
  "blocks"
  >::: [
         ( "block returns nil" >:: fun _ ->
           assert_values "{}" [ Value.Nil ] );
         ( "block executes inner statements" >:: fun _ ->
           assert_values "{ var x = 1; }" [ Value.Nil ] );
         ( "inner variable is not visible outside block" >:: fun _ ->
           assert_error "{ var x = 1; } x;"
             (Errors.UndefinedVariable { name = "x"; line = 1 }) );
         ( "block can read outer variable" >:: fun _ ->
           assert_values "var x = 1; { x; }" [ Value.Nil; Value.Nil ] );
         ( "block can reassign outer variable" >:: fun _ ->
           assert_values "var x = 1; { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 2.0 ] );
         ( "inner variable shadows outer variable" >:: fun _ ->
           assert_values "var x = 1; { var x = 2; x; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "nested blocks" >:: fun _ ->
           assert_values "var x = 1; { var y = 2; { x = x + y; } } x;"
             [ Value.Nil; Value.Nil; Value.Number 3.0 ] );
         ( "shadowed variable has the inner value inside the block" >:: fun _ ->
           assert_values "var x = 1; var y; { var x = 2; y = x; } y;"
             [ Value.Nil; Value.Nil; Value.Nil; Value.Number 2.0 ] );
         ( "reassigning a shadowing variable does not affect the outer one" >:: fun _ ->
           assert_values "var x = 1; { var x = 2; x = 3; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
       ]

let () = run_test_tt_main (test_list [ variables; assignment; blocks ])

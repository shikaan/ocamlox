open OUnit2
open Ocamlox

let ( >>= ) = Result.bind

let run src =
  let env = Environment.create () in
  Scanner.scan src >>= Parser.parse >>= fun s ->
  match Interpreter.execute env s with
  | Control.Normal v -> Ok v
  | Control.Return _ -> Ok []
  | Control.Throw e -> Error e

let join_values values = String.concat ", " (List.map Value.to_string values)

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
           assert_values "var s = \"hi\"; s;" [ Value.Nil; Value.String "hi" ]
         );
         ( "declare and read bool" >:: fun _ ->
           assert_values "var b = true; b;" [ Value.Nil; Value.Boolean true ] );
         ( "declare without initializer defaults to nil" >:: fun _ ->
           assert_values "var x; x;" [ Value.Nil; Value.Nil ] );
         ( "declare multiple and read" >:: fun _ ->
           assert_values "var a = 1; var b = 2; a;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "use variable in expression" >:: fun _ ->
           assert_values "var x = 3; x + 1;" [ Value.Nil; Value.Number 4.0 ] );
         ( "use variable in print" >:: fun _ ->
           assert_values "var x = 42; print x;" [ Value.Nil; Value.Nil ] );
         ( "undefined variable returns error" >:: fun _ ->
           assert_error "x;" (Errors.UndefinedVariable { name = "x"; line = 1 })
         );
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
         ( "assignment is an expression returning the assigned value"
         >:: fun _ ->
           assert_values "var x = 1; x = 2;" [ Value.Nil; Value.Number 2.0 ] );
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
         ("block returns nil" >:: fun _ -> assert_values "{}" [ Value.Nil ]);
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
         ( "reassigning a shadowing variable does not affect the outer one"
         >:: fun _ ->
           assert_values "var x = 1; { var x = 2; x = 3; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
       ]

let if_statement =
  "if"
  >::: [
         ( "truthy condition executes then branch" >:: fun _ ->
           assert_values "var x = 1; if true { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 2.0 ] );
         ( "falsy condition skips then branch" >:: fun _ ->
           assert_values "var x = 1; if false { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "nil condition is falsy" >:: fun _ ->
           assert_values "var x = 1; if nil { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "zero is truthy" >:: fun _ ->
           assert_values "var x = 1; if 0 { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 2.0 ] );
         ( "if returns nil" >:: fun _ ->
           assert_values "if true { 1; }" [ Value.Nil ] );
         ( "if without else on falsy condition returns nil" >:: fun _ ->
           assert_values "if false { 1; }" [ Value.Nil ] );
         ( "truthy condition with else executes then branch" >:: fun _ ->
           assert_values "var x; if true { x = 1; } else { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "falsy condition with else executes else branch" >:: fun _ ->
           assert_values "var x; if false { x = 1; } else { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 2.0 ] );
         ( "variable as truthy condition" >:: fun _ ->
           assert_values "var c = true; var x = 1; if c { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Nil; Value.Number 2.0 ] );
         ( "variable as falsy condition" >:: fun _ ->
           assert_values "var c = false; var x = 1; if c { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "expression as condition" >:: fun _ ->
           assert_values "var x = 1; if x > 0 { x = 2; } x;"
             [ Value.Nil; Value.Nil; Value.Number 2.0 ] );
         ( "then branch is scoped" >:: fun _ ->
           assert_error "if true { var inner = 1; } inner;"
             (Errors.UndefinedVariable { name = "inner"; line = 1 }) );
         ( "else branch is scoped" >:: fun _ ->
           assert_error "if false { 1; } else { var inner = 1; } inner;"
             (Errors.UndefinedVariable { name = "inner"; line = 1 }) );
         ( "nested if" >:: fun _ ->
           assert_values "var x = 0; if true { if true { x = 1; } } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "nested if with outer false" >:: fun _ ->
           assert_values "var x = 0; if false { if true { x = 1; } } x;"
             [ Value.Nil; Value.Nil; Value.Number 0.0 ] );
         ( "if can read outer variable" >:: fun _ ->
           assert_values "var x = 5; var y = 0; if x > 3 { y = x; } y;"
             [ Value.Nil; Value.Nil; Value.Nil; Value.Number 5.0 ] );
       ]

let logical =
  "logical"
  >::: [
         ( "true and true" >:: fun _ ->
           assert_values "true and true;" [ Value.Boolean true ] );
         ( "true and false" >:: fun _ ->
           assert_values "true and false;" [ Value.Boolean false ] );
         ( "false and true" >:: fun _ ->
           assert_values "false and true;" [ Value.Boolean false ] );
         ( "false and false" >:: fun _ ->
           assert_values "false and false;" [ Value.Boolean false ] );
         ( "true or true" >:: fun _ ->
           assert_values "true or true;" [ Value.Boolean true ] );
         ( "true or false" >:: fun _ ->
           assert_values "true or false;" [ Value.Boolean true ] );
         ( "false or true" >:: fun _ ->
           assert_values "false or true;" [ Value.Boolean true ] );
         ( "false or false" >:: fun _ ->
           assert_values "false or false;" [ Value.Boolean false ] );
         ( "and short-circuits on false left" >:: fun _ ->
           assert_values "false and x;" [ Value.Boolean false ] );
         ( "or short-circuits on true left" >:: fun _ ->
           assert_values "true or x;" [ Value.Boolean true ] );
         ( "nil is falsy for and" >:: fun _ ->
           assert_values "nil and true;" [ Value.Boolean false ] );
         ( "nil is falsy for or" >:: fun _ ->
           assert_values "nil or true;" [ Value.Boolean true ] );
         ( "zero is truthy for and" >:: fun _ ->
           assert_values "0 and true;" [ Value.Boolean true ] );
         ( "zero is truthy for or" >:: fun _ ->
           assert_values "0 or false;" [ Value.Boolean true ] );
         ( "and binds tighter than or" >:: fun _ ->
           assert_values "false and false or true;" [ Value.Boolean true ] );
         ( "and used in if condition" >:: fun _ ->
           assert_values "var x = 0; if true and true { x = 1; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
         ( "or used in if condition" >:: fun _ ->
           assert_values "var x = 0; if false or true { x = 1; } x;"
             [ Value.Nil; Value.Nil; Value.Number 1.0 ] );
       ]

let functions =
  "functions"
  >::: [
         ( "declare returns nil" >:: fun _ ->
           assert_values "fn f() {}" [ Value.Nil ] );
         ( "call with no params returns nil" >:: fun _ ->
           assert_values "fn f() {} f();" [ Value.Nil; Value.Nil ] );
         ( "explicit return nil" >:: fun _ ->
           assert_values "fn f() { return; } f();" [ Value.Nil; Value.Nil ] );
         ( "return value" >:: fun _ ->
           assert_values "fn f() { return 42; } f();"
             [ Value.Nil; Value.Number 42. ] );
         ( "params are bound" >:: fun _ ->
           assert_values "fn add(a, b) { return a + b; } add(1, 2);"
             [ Value.Nil; Value.Number 3. ] );
         ( "return exits early" >:: fun _ ->
           assert_values "fn f() { return 1; return 2; } f();"
             [ Value.Nil; Value.Number 1. ] );
         ( "function body is scoped" >:: fun _ ->
           assert_error "fn f() { var x = 1; } f(); x;"
             (Errors.UndefinedVariable { name = "x"; line = 1 }) );
         ( "closure reads outer variable" >:: fun _ ->
           assert_values "var x = 1; fn f() { return x; } f();"
             [ Value.Nil; Value.Nil; Value.Number 1. ] );
         ( "arity error too many args" >:: fun _ ->
           assert_error "fn f(a) {} f(1, 2);"
             (Errors.InvalidArity { expected = 1; got = 2; line = 1 }) );
         ( "arity error too few args" >:: fun _ ->
           assert_error "fn f(a, b) {} f(1);"
             (Errors.InvalidArity { expected = 2; got = 1; line = 1 }) );
         ( "calling a non-callable" >:: fun _ ->
           assert_error "1();" (Errors.NotCallable { line = 1 }) );
         ( "recursive function" >:: fun _ ->
           assert_values
             "fn fact(n) { if n <= 1 { return 1; } return n * fact(n - 1); } fact(5);"
             [ Value.Nil; Value.Number 120. ] );
         ( "function stored in variable" >:: fun _ ->
           assert_values "fn f() { return 7; } var g = f; g();"
             [ Value.Nil; Value.Nil; Value.Number 7. ] );
       ]

let () =
  run_test_tt_main
    (test_list [ variables; assignment; blocks; if_statement; logical; functions ])

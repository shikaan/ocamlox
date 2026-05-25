open OUnit2
open Ocamlox
open Expression

let assert_to_string expr expected =
  assert_equal ~printer:(fun s -> s) expected (to_string expr)

let literals =
  "literals"
  >::: [
         ( "string" >:: fun _ ->
           assert_to_string
             (Literal { value = Literal.String "hello" })
             "\"hello\"" );
         ( "number integer" >:: fun _ ->
           assert_to_string (Literal { value = Literal.Number 42.0 }) "42." );
         ( "number float" >:: fun _ ->
           assert_to_string (Literal { value = Literal.Number 3.14 }) "3.14" );
         ( "true" >:: fun _ ->
           assert_to_string (Literal { value = Literal.True }) "true" );
         ( "false" >:: fun _ ->
           assert_to_string (Literal { value = Literal.False }) "false" );
         ( "nil" >:: fun _ ->
           assert_to_string (Literal { value = Literal.Nil }) "nil" );
       ]

let unary =
  "unary"
  >::: [
         ( "minus" >:: fun _ ->
           assert_to_string
             (Unary
                {
                  operator = UnaryOperator.Minus;
                  right = Literal { value = Literal.Number 1.0 };
                })
             "(- 1.)" );
         ( "bang" >:: fun _ ->
           assert_to_string
             (Unary
                {
                  operator = UnaryOperator.Bang;
                  right = Literal { value = Literal.True };
                })
             "(! true)" );
       ]

let binary =
  "binary"
  >::: [
         ( "plus" >:: fun _ ->
           assert_to_string
             (Binary
                {
                  left = Literal { value = Literal.Number 1.0 };
                  operator = BinaryOperator.Plus;
                  right = Literal { value = Literal.Number 2.0 };
                })
             "(+ 1. 2.)" );
         ( "equal equal" >:: fun _ ->
           assert_to_string
             (Binary
                {
                  left = Literal { value = Literal.True };
                  operator = BinaryOperator.EqualEqual;
                  right = Literal { value = Literal.False };
                })
             "(== true false)" );
         ( "nested" >:: fun _ ->
           assert_to_string
             (Binary
                {
                  left =
                    Binary
                      {
                        left = Literal { value = Literal.Number 1.0 };
                        operator = BinaryOperator.Plus;
                        right = Literal { value = Literal.Number 2.0 };
                      };
                  operator = BinaryOperator.Star;
                  right = Literal { value = Literal.Number 3.0 };
                })
             "(* (+ 1. 2.) 3.)" );
       ]

let grouping =
  "grouping"
  >::: [
         ( "simple" >:: fun _ ->
           assert_to_string
             (Grouping { expr = Literal { value = Literal.Number 1.0 } })
             "(1.)" );
         ( "nested" >:: fun _ ->
           assert_to_string
             (Grouping
                { expr = Grouping { expr = Literal { value = Literal.Nil } } })
             "((nil))" );
       ]

let ternary =
  "ternary"
  >::: [
         ( "simple" >:: fun _ ->
           assert_to_string
             (Ternary
                {
                  left = Literal { value = Literal.True };
                  mid = Literal { value = Literal.Number 1.0 };
                  right = Literal { value = Literal.Number 2.0 };
                })
             "(if true 1. 2.)" );
         ( "nested in then" >:: fun _ ->
           assert_to_string
             (Ternary
                {
                  left = Literal { value = Literal.True };
                  mid =
                    Ternary
                      {
                        left = Literal { value = Literal.False };
                        mid = Literal { value = Literal.Number 1.0 };
                        right = Literal { value = Literal.Number 2.0 };
                      };
                  right = Literal { value = Literal.Number 3.0 };
                })
             "(if true (if false 1. 2.) 3.)" );
         ( "nested in else" >:: fun _ ->
           assert_to_string
             (Ternary
                {
                  left = Literal { value = Literal.True };
                  mid = Literal { value = Literal.Number 1.0 };
                  right =
                    Ternary
                      {
                        left = Literal { value = Literal.False };
                        mid = Literal { value = Literal.Number 2.0 };
                        right = Literal { value = Literal.Number 3.0 };
                      };
                })
             "(if true 1. (if false 2. 3.))" );
         ( "expression in then" >:: fun _ ->
           assert_to_string
             (Ternary
                {
                  left = Literal { value = Literal.True };
                  mid =
                    Binary
                      {
                        left = Literal { value = Literal.Number 1.0 };
                        operator = BinaryOperator.Plus;
                        right = Literal { value = Literal.Number 2.0 };
                      };
                  right = Literal { value = Literal.Number 3.0 };
                })
             "(if true (+ 1. 2.) 3.)" );
         ( "expression in else" >:: fun _ ->
           assert_to_string
             (Ternary
                {
                  left = Literal { value = Literal.True };
                  mid = Literal { value = Literal.Number 1.0 };
                  right =
                    Binary
                      {
                        left = Literal { value = Literal.Number 2.0 };
                        operator = BinaryOperator.Star;
                        right = Literal { value = Literal.Number 3.0 };
                      };
                })
             "(if true 1. (* 2. 3.))" );
         ( "comma in then" >:: fun _ ->
           assert_to_string
             (Ternary
                {
                  left = Literal { value = Literal.True };
                  mid =
                    Grouping
                      {
                        expr =
                          Binary
                            {
                              left = Literal { value = Literal.Number 1.0 };
                              operator = BinaryOperator.Comma;
                              right = Literal { value = Literal.Number 2.0 };
                            };
                      };
                  right = Literal { value = Literal.Number 3.0 };
                })
             "(if true ((, 1. 2.)) 3.)" );
         ( "comma in else" >:: fun _ ->
           assert_to_string
             (Ternary
                {
                  left = Literal { value = Literal.True };
                  mid = Literal { value = Literal.Number 1.0 };
                  right =
                    Grouping
                      {
                        expr =
                          Binary
                            {
                              left = Literal { value = Literal.Number 2.0 };
                              operator = BinaryOperator.Comma;
                              right = Literal { value = Literal.Number 3.0 };
                            };
                      };
                })
             "(if true 1. ((, 2. 3.)))" );
       ]

let () =
  run_test_tt_main (test_list [ literals; unary; binary; grouping; ternary ])

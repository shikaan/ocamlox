open OUnit2
open Ocamlox
open Expression

let loc node = Located.{ node; line = 0 }

let assert_to_string expr expected =
  assert_equal ~printer:(fun s -> s) expected (to_string expr)

let literals =
  "literals"
  >::: [
         ( "string" >:: fun _ ->
           assert_to_string
             (loc (Literal { value = Literal.String "hello" }))
             "\"hello\"" );
         ( "number integer" >:: fun _ ->
           assert_to_string (loc (Literal { value = Literal.Number 42.0 })) "42." );
         ( "number float" >:: fun _ ->
           assert_to_string (loc (Literal { value = Literal.Number 3.14 })) "3.14" );
         ( "true" >:: fun _ ->
           assert_to_string (loc (Literal { value = Literal.True })) "true" );
         ( "false" >:: fun _ ->
           assert_to_string (loc (Literal { value = Literal.False })) "false" );
         ( "nil" >:: fun _ ->
           assert_to_string (loc (Literal { value = Literal.Nil })) "nil" );
       ]

let unary =
  "unary"
  >::: [
         ( "minus" >:: fun _ ->
           assert_to_string
             (loc (Unary
                {
                  operator = UnaryOperator.Minus;
                  right = loc (Literal { value = Literal.Number 1.0 });
                }))
             "(- 1.)" );
         ( "bang" >:: fun _ ->
           assert_to_string
             (loc (Unary
                {
                  operator = UnaryOperator.Bang;
                  right = loc (Literal { value = Literal.True });
                }))
             "(! true)" );
       ]

let binary =
  "binary"
  >::: [
         ( "plus" >:: fun _ ->
           assert_to_string
             (loc (Binary
                {
                  left = loc (Literal { value = Literal.Number 1.0 });
                  operator = BinaryOperator.Plus;
                  right = loc (Literal { value = Literal.Number 2.0 });
                }))
             "(+ 1. 2.)" );
         ( "equal equal" >:: fun _ ->
           assert_to_string
             (loc (Binary
                {
                  left = loc (Literal { value = Literal.True });
                  operator = BinaryOperator.EqualEqual;
                  right = loc (Literal { value = Literal.False });
                }))
             "(== true false)" );
         ( "nested" >:: fun _ ->
           assert_to_string
             (loc (Binary
                {
                  left =
                    loc (Binary
                      {
                        left = loc (Literal { value = Literal.Number 1.0 });
                        operator = BinaryOperator.Plus;
                        right = loc (Literal { value = Literal.Number 2.0 });
                      });
                  operator = BinaryOperator.Star;
                  right = loc (Literal { value = Literal.Number 3.0 });
                }))
             "(* (+ 1. 2.) 3.)" );
       ]

let grouping =
  "grouping"
  >::: [
         ( "simple" >:: fun _ ->
           assert_to_string
             (loc (Grouping { expr = loc (Literal { value = Literal.Number 1.0 }) }))
             "(1.)" );
         ( "nested" >:: fun _ ->
           assert_to_string
             (loc (Grouping
                { expr = loc (Grouping { expr = loc (Literal { value = Literal.Nil }) }) }))
             "((nil))" );
       ]

let ternary =
  "ternary"
  >::: [
         ( "simple" >:: fun _ ->
           assert_to_string
             (loc (Ternary
                {
                  left = loc (Literal { value = Literal.True });
                  mid = loc (Literal { value = Literal.Number 1.0 });
                  right = loc (Literal { value = Literal.Number 2.0 });
                }))
             "(if true 1. 2.)" );
         ( "nested in then" >:: fun _ ->
           assert_to_string
             (loc (Ternary
                {
                  left = loc (Literal { value = Literal.True });
                  mid =
                    loc (Ternary
                      {
                        left = loc (Literal { value = Literal.False });
                        mid = loc (Literal { value = Literal.Number 1.0 });
                        right = loc (Literal { value = Literal.Number 2.0 });
                      });
                  right = loc (Literal { value = Literal.Number 3.0 });
                }))
             "(if true (if false 1. 2.) 3.)" );
         ( "nested in else" >:: fun _ ->
           assert_to_string
             (loc (Ternary
                {
                  left = loc (Literal { value = Literal.True });
                  mid = loc (Literal { value = Literal.Number 1.0 });
                  right =
                    loc (Ternary
                      {
                        left = loc (Literal { value = Literal.False });
                        mid = loc (Literal { value = Literal.Number 2.0 });
                        right = loc (Literal { value = Literal.Number 3.0 });
                      });
                }))
             "(if true 1. (if false 2. 3.))" );
         ( "expression in then" >:: fun _ ->
           assert_to_string
             (loc (Ternary
                {
                  left = loc (Literal { value = Literal.True });
                  mid =
                    loc (Binary
                      {
                        left = loc (Literal { value = Literal.Number 1.0 });
                        operator = BinaryOperator.Plus;
                        right = loc (Literal { value = Literal.Number 2.0 });
                      });
                  right = loc (Literal { value = Literal.Number 3.0 });
                }))
             "(if true (+ 1. 2.) 3.)" );
         ( "expression in else" >:: fun _ ->
           assert_to_string
             (loc (Ternary
                {
                  left = loc (Literal { value = Literal.True });
                  mid = loc (Literal { value = Literal.Number 1.0 });
                  right =
                    loc (Binary
                      {
                        left = loc (Literal { value = Literal.Number 2.0 });
                        operator = BinaryOperator.Star;
                        right = loc (Literal { value = Literal.Number 3.0 });
                      });
                }))
             "(if true 1. (* 2. 3.))" );
         ( "comma in then" >:: fun _ ->
           assert_to_string
             (loc (Ternary
                {
                  left = loc (Literal { value = Literal.True });
                  mid =
                    loc (Grouping
                      {
                        expr =
                          loc (Binary
                            {
                              left = loc (Literal { value = Literal.Number 1.0 });
                              operator = BinaryOperator.Comma;
                              right = loc (Literal { value = Literal.Number 2.0 });
                            });
                      });
                  right = loc (Literal { value = Literal.Number 3.0 });
                }))
             "(if true ((, 1. 2.)) 3.)" );
         ( "comma in else" >:: fun _ ->
           assert_to_string
             (loc (Ternary
                {
                  left = loc (Literal { value = Literal.True });
                  mid = loc (Literal { value = Literal.Number 1.0 });
                  right =
                    loc (Grouping
                      {
                        expr =
                          loc (Binary
                            {
                              left = loc (Literal { value = Literal.Number 2.0 });
                              operator = BinaryOperator.Comma;
                              right = loc (Literal { value = Literal.Number 3.0 });
                            });
                      });
                }))
             "(if true 1. ((, 2. 3.)))" );
       ]

let () =
  run_test_tt_main (test_list [ literals; unary; binary; grouping; ternary ])

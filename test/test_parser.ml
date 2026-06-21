open OUnit2
open Ocamlox
open Expression

let loc node = Located.{ node; line = 0; id = 0 }

let assert_parse (src : string) (expected : (Statement.t list, Errors.t) result)
    =
  let print_result = function
    | Ok stmts -> String.concat "\n" (List.map Statement.to_string stmts)
    | Error e -> Errors.to_string e src
  in
  let result = Result.bind (Scanner.scan src) Parser.parse in
  match (result, expected) with
  | Ok parsed, Ok expected_stmts ->
      assert_equal ~printer:Fun.id
        (String.concat "\n" (List.map Statement.to_string expected_stmts))
        (String.concat "\n" (List.map Statement.to_string parsed))
  | _ -> assert_equal ~printer:print_result expected result

let literals =
  "literals"
  >::: [
         ( "number" >:: fun _ ->
           assert_parse "123;"
             (Ok
                [
                  Statement.Expression
                    (loc (Literal { value = Literal.Number 123.0 }));
                ]) );
         ( "float" >:: fun _ ->
           assert_parse "3.14;"
             (Ok
                [
                  Statement.Expression
                    (loc (Literal { value = Literal.Number 3.14 }));
                ]) );
         ( "string" >:: fun _ ->
           assert_parse "\"hello\";"
             (Ok
                [
                  Statement.Expression
                    (loc (Literal { value = Literal.String "hello" }));
                ]) );
         ( "empty string" >:: fun _ ->
           assert_parse "\"\";"
             (Ok
                [
                  Statement.Expression
                    (loc (Literal { value = Literal.String "" }));
                ]) );
         ( "true" >:: fun _ ->
           assert_parse "true;"
             (Ok
                [
                  Statement.Expression (loc (Literal { value = Literal.True }));
                ]) );
         ( "false" >:: fun _ ->
           assert_parse "false;"
             (Ok
                [
                  Statement.Expression (loc (Literal { value = Literal.False }));
                ]) );
         ( "nil" >:: fun _ ->
           assert_parse "nil;"
             (Ok
                [ Statement.Expression (loc (Literal { value = Literal.Nil })) ])
         );
       ]

let unary =
  "unary"
  >::: [
         ( "bang" >:: fun _ ->
           assert_parse "!true;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Unary
                          {
                            operator = UnaryOperator.Bang;
                            right = loc (Literal { value = Literal.True });
                          }));
                ]) );
         ( "minus" >:: fun _ ->
           assert_parse "-1;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Unary
                          {
                            operator = UnaryOperator.Minus;
                            right = loc (Literal { value = Literal.Number 1.0 });
                          }));
                ]) );
         ( "double bang" >:: fun _ ->
           assert_parse "!!true;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Unary
                          {
                            operator = UnaryOperator.Bang;
                            right =
                              loc
                                (Unary
                                   {
                                     operator = UnaryOperator.Bang;
                                     right =
                                       loc (Literal { value = Literal.True });
                                   });
                          }));
                ]) );
         ( "minus minus" >:: fun _ ->
           assert_parse "--1;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Unary
                          {
                            operator = UnaryOperator.Minus;
                            right =
                              loc
                                (Unary
                                   {
                                     operator = UnaryOperator.Minus;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                   });
                          }));
                ]) );
         ( "bang minus" >:: fun _ ->
           assert_parse "!-1;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Unary
                          {
                            operator = UnaryOperator.Bang;
                            right =
                              loc
                                (Unary
                                   {
                                     operator = UnaryOperator.Minus;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                   });
                          }));
                ]) );
       ]

let factor =
  "factor"
  >::: [
         ( "multiply" >:: fun _ ->
           assert_parse "2 * 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 2.0 });
                            operator = BinaryOperator.Star;
                            right = loc (Literal { value = Literal.Number 3.0 });
                          }));
                ]) );
         ( "divide" >:: fun _ ->
           assert_parse "6 / 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 6.0 });
                            operator = BinaryOperator.Slash;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
       ]

let term =
  "term"
  >::: [
         ( "add" >:: fun _ ->
           assert_parse "1 + 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.Plus;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
         ( "subtract" >:: fun _ ->
           assert_parse "3 - 1;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 3.0 });
                            operator = BinaryOperator.Minus;
                            right = loc (Literal { value = Literal.Number 1.0 });
                          }));
                ]) );
       ]

let comparison =
  "comparison"
  >::: [
         ( "less" >:: fun _ ->
           assert_parse "1 < 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.Less;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
         ( "less equal" >:: fun _ ->
           assert_parse "1 <= 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.LessEqual;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
         ( "greater" >:: fun _ ->
           assert_parse "1 > 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.Greater;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
         ( "greater equal" >:: fun _ ->
           assert_parse "1 >= 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.GreaterEqual;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
       ]

let equality =
  "equality"
  >::: [
         ( "equal equal" >:: fun _ ->
           assert_parse "1 == 1;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.EqualEqual;
                            right = loc (Literal { value = Literal.Number 1.0 });
                          }));
                ]) );
         ( "bang equal" >:: fun _ ->
           assert_parse "1 != 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.BangEqual;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
       ]

let grouping =
  "grouping"
  >::: [
         ( "parenthesized literal" >:: fun _ ->
           assert_parse "(1);"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Grouping
                          {
                            expr = loc (Literal { value = Literal.Number 1.0 });
                          }));
                ]) );
         ( "parenthesized expression" >:: fun _ ->
           assert_parse "(1 + 2);"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Grouping
                          {
                            expr =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                     operator = BinaryOperator.Plus;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                   });
                          }));
                ]) );
       ]

let precedence =
  "precedence"
  >::: [
         ( "multiply before add" >:: fun _ ->
           assert_parse "1 + 2 * 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.Plus;
                            right =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                     operator = BinaryOperator.Star;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 3.0 });
                                   });
                          }));
                ]) );
         ( "grouping overrides precedence" >:: fun _ ->
           assert_parse "(1 + 2) * 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left =
                              loc
                                (Grouping
                                   {
                                     expr =
                                       loc
                                         (Binary
                                            {
                                              left =
                                                loc
                                                  (Literal
                                                     {
                                                       value =
                                                         Literal.Number 1.0;
                                                     });
                                              operator = BinaryOperator.Plus;
                                              right =
                                                loc
                                                  (Literal
                                                     {
                                                       value =
                                                         Literal.Number 2.0;
                                                     });
                                            });
                                   });
                            operator = BinaryOperator.Star;
                            right = loc (Literal { value = Literal.Number 3.0 });
                          }));
                ]) );
         ( "unary before binary" >:: fun _ ->
           assert_parse "-2 * 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left =
                              loc
                                (Unary
                                   {
                                     operator = UnaryOperator.Minus;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                   });
                            operator = BinaryOperator.Star;
                            right = loc (Literal { value = Literal.Number 3.0 });
                          }));
                ]) );
         ( "comparison before equality" >:: fun _ ->
           assert_parse "1 < 2 == true;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                     operator = BinaryOperator.Less;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                   });
                            operator = BinaryOperator.EqualEqual;
                            right = loc (Literal { value = Literal.True });
                          }));
                ]) );
         ( "comma has lowest precedence" >:: fun _ ->
           assert_parse "1 == 2, 1;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 1. });
                                     operator = BinaryOperator.EqualEqual;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2. });
                                   });
                            operator = BinaryOperator.Comma;
                            right = loc (Literal { value = Literal.Number 1. });
                          }));
                ]) );
         ( "comma is looser than assignment" >:: fun _ ->
           assert_parse "x = 1, 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left =
                              loc
                                (Assignment
                                   {
                                     name = "x";
                                     value =
                                       loc
                                         (Literal { value = Literal.Number 1. });
                                   });
                            operator = BinaryOperator.Comma;
                            right = loc (Literal { value = Literal.Number 2. });
                          }));
                ]) );
       ]

let ternary =
  "ternary"
  >::: [
         ( "basic" >:: fun _ ->
           assert_parse "true ? 1 : 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left = loc (Literal { value = Literal.True });
                            mid = loc (Literal { value = Literal.Number 1.0 });
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
         ( "nested in then" >:: fun _ ->
           assert_parse "true ? false ? 1 : 2 : 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left = loc (Literal { value = Literal.True });
                            mid =
                              loc
                                (Ternary
                                   {
                                     left =
                                       loc (Literal { value = Literal.False });
                                     mid =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                   });
                            right = loc (Literal { value = Literal.Number 3.0 });
                          }));
                ]) );
         ( "nested in else" >:: fun _ ->
           assert_parse "true ? 1 : false ? 2 : 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left = loc (Literal { value = Literal.True });
                            mid = loc (Literal { value = Literal.Number 1.0 });
                            right =
                              loc
                                (Ternary
                                   {
                                     left =
                                       loc (Literal { value = Literal.False });
                                     mid =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 3.0 });
                                   });
                          }));
                ]) );
         ( "expression in condition" >:: fun _ ->
           assert_parse "1 == 1 ? true : false;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                     operator = BinaryOperator.EqualEqual;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                   });
                            mid = loc (Literal { value = Literal.True });
                            right = loc (Literal { value = Literal.False });
                          }));
                ]) );
         ( "expression in then" >:: fun _ ->
           assert_parse "true ? 1 + 2 : 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left = loc (Literal { value = Literal.True });
                            mid =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                     operator = BinaryOperator.Plus;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                   });
                            right = loc (Literal { value = Literal.Number 3.0 });
                          }));
                ]) );
         ( "expression in else" >:: fun _ ->
           assert_parse "true ? 1 : 2 * 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left = loc (Literal { value = Literal.True });
                            mid = loc (Literal { value = Literal.Number 1.0 });
                            right =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                     operator = BinaryOperator.Star;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 3.0 });
                                   });
                          }));
                ]) );
         ( "comma in then via grouping" >:: fun _ ->
           assert_parse "true ? (1, 2) : 3;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left = loc (Literal { value = Literal.True });
                            mid =
                              loc
                                (Grouping
                                   {
                                     expr =
                                       loc
                                         (Binary
                                            {
                                              left =
                                                loc
                                                  (Literal
                                                     {
                                                       value =
                                                         Literal.Number 1.0;
                                                     });
                                              operator = BinaryOperator.Comma;
                                              right =
                                                loc
                                                  (Literal
                                                     {
                                                       value =
                                                         Literal.Number 2.0;
                                                     });
                                            });
                                   });
                            right = loc (Literal { value = Literal.Number 3.0 });
                          }));
                ]) );
         ( "comma in else via grouping" >:: fun _ ->
           assert_parse "true ? 1 : (2, 3);"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Ternary
                          {
                            left = loc (Literal { value = Literal.True });
                            mid = loc (Literal { value = Literal.Number 1.0 });
                            right =
                              loc
                                (Grouping
                                   {
                                     expr =
                                       loc
                                         (Binary
                                            {
                                              left =
                                                loc
                                                  (Literal
                                                     {
                                                       value =
                                                         Literal.Number 2.0;
                                                     });
                                              operator = BinaryOperator.Comma;
                                              right =
                                                loc
                                                  (Literal
                                                     {
                                                       value =
                                                         Literal.Number 3.0;
                                                     });
                                            });
                                   });
                          }));
                ]) );
         ( "missing colon hits EOF" >:: fun _ ->
           assert_parse "true ? 1"
             (Error
                (Errors.InvalidExpression
                   { line = 1; got = "EOF"; expected = ":" })) );
         ( "missing colon hits EOF on later line" >:: fun _ ->
           assert_parse "true ?\n1"
             (Error
                (Errors.InvalidExpression
                   { line = 2; got = "EOF"; expected = ":" })) );
         ( "invalid token where colon expected" >:: fun _ ->
           assert_parse "true ? 1 )"
             (Error
                (Errors.InvalidExpression
                   { line = 1; got = ")"; expected = ":" })) );
       ]

let errors =
  "errors"
  >::: [
         ( "unterminated grouping" >:: fun _ ->
           assert_parse "(1"
             (Error
                (Errors.InvalidExpression
                   { line = 1; got = "EOF"; expected = ")" })) );
         ( "unterminated grouping on later line" >:: fun _ ->
           assert_parse "(\n1"
             (Error
                (Errors.InvalidExpression
                   { line = 2; got = "EOF"; expected = ")" })) );
         ( "invalid token" >:: fun _ ->
           assert_parse ")"
             (Error
                (Errors.InvalidExpression
                   { line = 1; got = ")"; expected = "literal" })) );
         ( "scan error propagates" >:: fun _ ->
           assert_parse "@"
             (Error (Errors.UnexpectedToken { line = 1; token = '@' })) );
       ]

let var_decl =
  "var_decl"
  >::: [
         ( "with initializer" >:: fun _ ->
           assert_parse "var x = 1;"
             (Ok
                [
                  Statement.Var
                    {
                      name = "x";
                      value = loc (Literal { value = Literal.Number 1.0 });
                    };
                ]) );
         ( "without initializer defaults to nil" >:: fun _ ->
           assert_parse "var x;"
             (Ok
                [
                  Statement.Var
                    {
                      name = "x";
                      value = loc (Literal { value = Literal.Nil });
                    };
                ]) );
         ( "missing identifier" >:: fun _ ->
           assert_parse "var 1;"
             (Error
                (Errors.InvalidDeclaration
                   { line = 1; got = "1."; expected = "identifier" })) );
         ( "missing semicolon" >:: fun _ ->
           assert_parse "var x = 1"
             (Error
                (Errors.InvalidExpression
                   { line = 1; got = "EOF"; expected = ";" })) );
       ]

let logical =
  "logical"
  >::: [
         ( "and" >:: fun _ ->
           assert_parse "true and false;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Logical
                          {
                            left = loc (Literal { value = Literal.True });
                            operator = LogicalOperator.And;
                            right = loc (Literal { value = Literal.False });
                          }));
                ]) );
         ( "or" >:: fun _ ->
           assert_parse "true or false;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Logical
                          {
                            left = loc (Literal { value = Literal.True });
                            operator = LogicalOperator.Or;
                            right = loc (Literal { value = Literal.False });
                          }));
                ]) );
         ( "and binds tighter than or" >:: fun _ ->
           assert_parse "true and false or true;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Logical
                          {
                            left =
                              loc
                                (Logical
                                   {
                                     left =
                                       loc (Literal { value = Literal.True });
                                     operator = LogicalOperator.And;
                                     right =
                                       loc (Literal { value = Literal.False });
                                   });
                            operator = LogicalOperator.Or;
                            right = loc (Literal { value = Literal.True });
                          }));
                ]) );
         ( "or with and on right" >:: fun _ ->
           assert_parse "true or false and true;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Logical
                          {
                            left = loc (Literal { value = Literal.True });
                            operator = LogicalOperator.Or;
                            right =
                              loc
                                (Logical
                                   {
                                     left =
                                       loc (Literal { value = Literal.False });
                                     operator = LogicalOperator.And;
                                     right =
                                       loc (Literal { value = Literal.True });
                                   });
                          }));
                ]) );
         ( "logical lower precedence than equality" >:: fun _ ->
           assert_parse "1 == 1 and 2 == 2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Logical
                          {
                            left =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                     operator = BinaryOperator.EqualEqual;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                   });
                            operator = LogicalOperator.And;
                            right =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                     operator = BinaryOperator.EqualEqual;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                   });
                          }));
                ]) );
       ]

let range =
  "range"
  >::: [
         ( "literal endpoints" >:: fun _ ->
           assert_parse "1..2;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left = loc (Literal { value = Literal.Number 1.0 });
                            operator = BinaryOperator.Range;
                            right = loc (Literal { value = Literal.Number 2.0 });
                          }));
                ]) );
         ( "lower precedence than term" >:: fun _ ->
           assert_parse "1 + 2 .. 3 + 4;"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Binary
                          {
                            left =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 1.0 });
                                     operator = BinaryOperator.Plus;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 2.0 });
                                   });
                            operator = BinaryOperator.Range;
                            right =
                              loc
                                (Binary
                                   {
                                     left =
                                       loc
                                         (Literal { value = Literal.Number 3.0 });
                                     operator = BinaryOperator.Plus;
                                     right =
                                       loc
                                         (Literal { value = Literal.Number 4.0 });
                                   });
                          }));
                ]) );
       ]

let for_loop =
  "for"
  >::: [
         ( "range" >:: fun _ ->
           assert_parse "for var i in 1..2 { print i; }"
             (Ok
                [
                  Statement.ForRange
                    {
                      var = "i";
                      range =
                        loc
                          (Binary
                             {
                               left =
                                 loc (Literal { value = Literal.Number 1.0 });
                               operator = BinaryOperator.Range;
                               right =
                                 loc (Literal { value = Literal.Number 2.0 });
                             });
                      body = [ Statement.Print (loc (Variable { name = "i" })) ];
                    };
                ]) );
         ( "descending range" >:: fun _ ->
           assert_parse "for var i in 10..4 { print i; }"
             (Ok
                [
                  Statement.ForRange
                    {
                      var = "i";
                      range =
                        loc
                          (Binary
                             {
                               left =
                                 loc (Literal { value = Literal.Number 10.0 });
                               operator = BinaryOperator.Range;
                               right =
                                 loc (Literal { value = Literal.Number 4.0 });
                             });
                      body = [ Statement.Print (loc (Variable { name = "i" })) ];
                    };
                ]) );
         ( "bare number iterates once" >:: fun _ ->
           assert_parse "for var i in 5 { print i; }"
             (Ok
                [
                  Statement.ForRange
                    {
                      var = "i";
                      range = loc (Literal { value = Literal.Number 5.0 });
                      body = [ Statement.Print (loc (Variable { name = "i" })) ];
                    };
                ]) );
         ( "condition form" >:: fun _ ->
           assert_parse "for true { print 1; }"
             (Ok
                [
                  Statement.For
                    {
                      condition = loc (Literal { value = Literal.True });
                      body =
                        [
                          Statement.Print
                            (loc (Literal { value = Literal.Number 1.0 }));
                        ];
                    };
                ]) );
         ( "missing body brace" >:: fun _ ->
           assert_parse "for var i in 1..2"
             (Error
                (Errors.UnterminatedStatement
                   { line = 1; got = "EOF"; expected = "{" })) );
       ]

let call =
  "call"
  >::: [
         ( "no args" >:: fun _ ->
           assert_parse "f();"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Call
                          { callee = loc (Variable { name = "f" }); args = [] }));
                ]) );
         ( "one arg" >:: fun _ ->
           assert_parse "f(1);"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Call
                          {
                            callee = loc (Variable { name = "f" });
                            args =
                              [ loc (Literal { value = Literal.Number 1. }) ];
                          }));
                ]) );
         ( "multiple args" >:: fun _ ->
           assert_parse "f(1, 2);"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Call
                          {
                            callee = loc (Variable { name = "f" });
                            args =
                              [
                                loc (Literal { value = Literal.Number 1. });
                                loc (Literal { value = Literal.Number 2. });
                              ];
                          }));
                ]) );
         ( "chained call" >:: fun _ ->
           assert_parse "f()();"
             (Ok
                [
                  Statement.Expression
                    (loc
                       (Call
                          {
                            callee =
                              loc
                                (Call
                                   {
                                     callee = loc (Variable { name = "f" });
                                     args = [];
                                   });
                            args = [];
                          }));
                ]) );
         ( "too many arguments" >:: fun _ ->
           let args = String.concat "," (List.init 256 (fun _ -> "1")) in
           assert_parse
             ("f(" ^ args ^ ");")
             (Error (Errors.TooManyArguments { max = 255; line = 1 })) );
       ]

let function_decl =
  "function_decl"
  >::: [
         ( "no params empty body" >:: fun _ ->
           assert_parse "fn f() {}"
             (Ok [ Statement.Function { name = "f"; params = []; body = [] } ])
         );
         ( "one param" >:: fun _ ->
           assert_parse "fn f(x) {}"
             (Ok
                [
                  Statement.Function { name = "f"; params = [ "x" ]; body = [] };
                ]) );
         ( "multiple params" >:: fun _ ->
           assert_parse "fn f(a, b, c) {}"
             (Ok
                [
                  Statement.Function
                    { name = "f"; params = [ "a"; "b"; "c" ]; body = [] };
                ]) );
         ( "body with return value" >:: fun _ ->
           assert_parse "fn f() { return 1; }"
             (Ok
                [
                  Statement.Function
                    {
                      name = "f";
                      params = [];
                      body =
                        [
                          Statement.Return
                            (Some (loc (Literal { value = Literal.Number 1. })));
                        ];
                    };
                ]) );
         ( "body with bare return" >:: fun _ ->
           assert_parse "fn f() { return; }"
             (Ok
                [
                  Statement.Function
                    {
                      name = "f";
                      params = [];
                      body = [ Statement.Return None ];
                    };
                ]) );
         ( "missing function name" >:: fun _ ->
           assert_parse "fn() {}"
             (Error
                (Errors.InvalidDeclaration
                   { line = 1; got = "("; expected = "identifier" })) );
         ( "missing opening paren" >:: fun _ ->
           assert_parse "fn f {}"
             (Error
                (Errors.InvalidExpression
                   { line = 1; got = "{"; expected = "(" })) );
         ( "unterminated param list" >:: fun _ ->
           assert_parse "fn f("
             (Error
                (Errors.UnterminatedStatement
                   { line = 1; got = "EOF"; expected = "identifier" })) );
         ( "missing body brace" >:: fun _ ->
           assert_parse "fn f()"
             (Error
                (Errors.InvalidExpression
                   { line = 1; got = "EOF"; expected = "{" })) );
       ]

let () =
  run_test_tt_main
    (test_list
       [
         literals;
         unary;
         factor;
         term;
         comparison;
         equality;
         grouping;
         precedence;
         ternary;
         range;
         for_loop;
         errors;
         var_decl;
         logical;
         call;
         function_decl;
       ])

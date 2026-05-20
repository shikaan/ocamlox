open OUnit2
open Ocamlox

let print l =
  match l with
  | Ok l ->
      List.fold_left (fun a i -> a ^ TokenType.to_string i ^ ", ") "[" l ^ "]"
  | Error e -> Errors.to_string e

let ok toks = Ok (toks @ [ TokenType.EOF ])

let single_char =
  "single character"
  >::: [
         ( "left paren" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "(") (ok [ LeftParen ]) );
         ( "right paren" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan ")") (ok [ RightParen ]) );
         ( "left brace" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "{") (ok [ LeftBrace ]) );
         ( "right brace" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "}") (ok [ RightBrace ]) );
         ( "comma" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan ",") (ok [ Comma ]) );
         ( "dot" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan ".") (ok [ Dot ]) );
         ( "minus" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "-") (ok [ Minus ]) );
         ( "plus" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "+") (ok [ Plus ]) );
         ( "semicolon" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan ";") (ok [ Semicolon ]) );
         ( "star" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "*") (ok [ Star ]) );
       ]

let multiple =
  "multiple tokens"
  >::: [
         ( "two tokens" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "()")
             (ok [ LeftParen; RightParen ]) );
         ( "mixed tokens" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "{,}")
             (ok [ LeftBrace; Comma; RightBrace ]) );
         ( "empty string" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "") (ok []) );
       ]

let errors =
  "errors"
  >::: [
         ( "unrecognized character" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "@")
             (Error
                (Errors.UnexpectedToken { linenr = 1; line = "@"; token = '@' }))
         );
         ( "error stops scanning" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "(@")
             (Error
                (Errors.UnexpectedToken
                   { linenr = 1; line = "(@"; token = '@' })) );
       ]

let operators =
  "operators"
  >::: [
         ( "bang" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "!") (ok [ Bang ]) );
         ( "bang equal" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "!=") (ok [ BangEqual ]) );
         ( "equal" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "=") (ok [ Equal ]) );
         ( "equal equal" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "==") (ok [ EqualEqual ])
         );
         ( "less" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "<") (ok [ Less ]) );
         ( "less equal" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "<=") (ok [ LessEqual ]) );
         ( "greater" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan ">") (ok [ Greater ]) );
         ( "greater equal" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan ">=") (ok [ GreaterEqual ])
         );
       ]

let newlines =
  "newlines"
  >::: [
         ( "error on line 2" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "\n@")
             (Error
                (Errors.UnexpectedToken { linenr = 2; line = "@"; token = '@' }))
         );
         ( "error on line 3" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "\n\n@")
             (Error
                (Errors.UnexpectedToken { linenr = 3; line = "@"; token = '@' }))
         );
       ]

let comments =
  "comments"
  >::: [
         ( "slash" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "/") (ok [ Slash ]) );
         ( "comment is ignored" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "//") (ok []) );
         ( "comment with text is ignored" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "// this is a comment")
             (ok []) );
         ( "comment does not consume next line" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "// comment\n(")
             (ok [ LeftParen ]) );
       ]

let strings =
  "strings"
  >::: [
         ( "simple string" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"hello\"")
             (ok [ String "hello" ]) );
         ( "empty string literal" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "\"\"") (ok [ String "" ])
         );
         ( "string in context" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "(\"hello\")")
             (ok [ LeftParen; String "hello"; RightParen ]) );
         ( "unterminated string" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"hello")
             (Error
                (Errors.UnterminatedString
                   { linenr = 1; line = "\"hello"; partial = "hello" })) );
         ( "unterminated empty string" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"")
             (Error
                (Errors.UnterminatedString
                   { linenr = 1; line = "\""; partial = "" })) );
         ( "multiline string" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"foo\nbar\"")
             (ok [ String "foo\nbar" ]) );
         ( "multiline string updates line number" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"foo\nbar\"\n@")
             (Error
                (Errors.UnexpectedToken
                   { linenr = 3; line = "@"; token = '@' })) );
         ( "unterminated multiline string reports last line" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"foo\nbar")
             (Error
                (Errors.UnterminatedString
                   { linenr = 2; line = "bar"; partial = "foo\nbar" })) );
       ]

let line_reporting =
  "line reporting"
  >::: [
         ( "error includes line content" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "()@")
             (Error
                (Errors.UnexpectedToken
                   { linenr = 1; line = "()@"; token = '@' })) );
         ( "error includes correct line on second line" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "()\n@")
             (Error
                (Errors.UnexpectedToken
                   { linenr = 2; line = "@"; token = '@' })) );
         ( "unterminated string includes line content" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"hello")
             (Error
                (Errors.UnterminatedString
                   { linenr = 1; line = "\"hello"; partial = "hello" })) );
       ]

let () =
  run_test_tt_main
    (test_list
       [
         single_char;
         multiple;
         operators;
         errors;
         newlines;
         comments;
         strings;
         line_reporting;
       ])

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
         ( "unterminated string with spaces" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\"hello world")
             (Error
                (Errors.UnterminatedString
                   { linenr = 1; line = "\"hello world"; partial = "hello world" })) );
         ( "unterminated string in context includes full line" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "(\"hello")
             (Error
                (Errors.UnterminatedString
                   { linenr = 1; line = "(\"hello"; partial = "hello" })) );
         ( "unterminated string on second line" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "\n\"hello")
             (Error
                (Errors.UnterminatedString
                   { linenr = 2; line = "\"hello"; partial = "hello" })) );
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

let numbers =
  "numbers"
  >::: [
         ( "integer" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "123")
             (ok [ Number 123.0 ]) );
         ( "float" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "3.14")
             (ok [ Number 3.14 ]) );
         ( "negative integer" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "-1")
             (ok [ Minus; Number 1.0 ]) );
         ( "negative float" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "-1.5")
             (ok [ Minus; Number 1.5 ]) );
         ( "positive integer" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "+42")
             (ok [ Plus; Number 42.0 ]) );
         ( "positive float" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "+2.5")
             (ok [ Plus; Number 2.5 ]) );
         ( "invalid number" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "1.2.3")
             (Error
                (Errors.InvalidNumber
                   { linenr = 1; line = "1.2.3"; partial = "1.2.3" })) );
         ( "double dot" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "1..2")
             (Error
                (Errors.InvalidNumber
                   { linenr = 1; line = "1..2"; partial = "1..2" })) );
         ( "many dots" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "1.2.3.4")
             (Error
                (Errors.InvalidNumber
                   { linenr = 1; line = "1.2.3.4"; partial = "1.2.3.4" })) );
         ( "invalid number on second line" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "\n1.2.3")
             (Error
                (Errors.InvalidNumber
                   { linenr = 2; line = "1.2.3"; partial = "1.2.3" })) );
         ( "invalid number in context includes full line" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "(1.2.3)")
             (Error
                (Errors.InvalidNumber
                   { linenr = 1; line = "(1.2.3)"; partial = "1.2.3" })) );
         ( "leading dot is a dot token not a number" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan ".123")
             (ok [ Dot; Number 123.0 ]) );
         ( "trailing dot" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "123.")
             (ok [ Number 123.0 ]) );
         ( "number followed by letters" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "123dasd")
             (Error
                (Errors.UnexpectedToken
                   { linenr = 1; line = "123dasd"; token = 'd' })) );
       ]

let keywords =
  "keywords"
  >::: [
         ( "and" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "and") (ok [ And ]) );
         ( "class" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "class") (ok [ Class ]) );
         ( "else" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "else") (ok [ Else ]) );
         ( "false" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "false") (ok [ False ]) );
         ( "for" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "for") (ok [ For ]) );
         ( "fn" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "fn") (ok [ Fun ]) );
         ( "if" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "if") (ok [ If ]) );
         ( "nil" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "nil") (ok [ Nil ]) );
         ( "or" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "or") (ok [ Or ]) );
         ( "print" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "print") (ok [ Print ]) );
         ( "return" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "return") (ok [ Return ]) );
         ( "super" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "super") (ok [ Super ]) );
         ( "this" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "this") (ok [ This ]) );
         ( "true" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "true") (ok [ True ]) );
         ( "var" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "var") (ok [ Var ]) );
         ( "while" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "while") (ok [ While ]) );
         ( "identifier" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "foo")
             (ok [ Identifier "foo" ]) );
         ( "identifier with underscore" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "foo_bar")
             (ok [ Identifier "foo_bar" ]) );
         ( "keyword prefix is identifier" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "andmore")
             (ok [ Identifier "andmore" ]) );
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
         numbers;
         keywords;
       ])

open OUnit2
open Ocamlox
open Token
open Located

let assert_scan (src : string) expected =
  let print l =
    match l with
    | Ok l -> List.fold_left (fun a i -> a ^ to_string i ^ ", ") "[" l ^ "]"
    | Error e -> Errors.to_string e src
  in
  let result = Scanner.scan src |> Result.map (List.map (fun t -> t.node)) in
  assert_equal ~printer:print expected result

let single_char =
  "single character"
  >::: [
         ("left paren" >:: fun _ -> assert_scan "(" (Ok [ LeftParen; EOF ]));
         ("right paren" >:: fun _ -> assert_scan ")" (Ok [ RightParen; EOF ]));
         ("left brace" >:: fun _ -> assert_scan "{" (Ok [ LeftBrace; EOF ]));
         ("right brace" >:: fun _ -> assert_scan "}" (Ok [ RightBrace; EOF ]));
         ("comma" >:: fun _ -> assert_scan "," (Ok [ Comma; EOF ]));
         ("dot" >:: fun _ -> assert_scan "." (Ok [ Dot; EOF ]));
         ("minus" >:: fun _ -> assert_scan "-" (Ok [ Minus; EOF ]));
         ("plus" >:: fun _ -> assert_scan "+" (Ok [ Plus; EOF ]));
         ("semicolon" >:: fun _ -> assert_scan ";" (Ok [ Semicolon; EOF ]));
         ("star" >:: fun _ -> assert_scan "*" (Ok [ Star; EOF ]));
         ( "question mark" >:: fun _ ->
           assert_scan "?" (Ok [ QuestionMark; EOF ]) );
         ("colon" >:: fun _ -> assert_scan ":" (Ok [ Colon; EOF ]));
       ]

let multiple =
  "multiple tokens"
  >::: [
         ( "two tokens" >:: fun _ ->
           assert_scan "()" (Ok [ LeftParen; RightParen; EOF ]) );
         ( "mixed tokens" >:: fun _ ->
           assert_scan "{,}" (Ok [ LeftBrace; Comma; RightBrace; EOF ]) );
         ("empty string" >:: fun _ -> assert_scan "" (Ok [ EOF ]));
       ]

let errors =
  "errors"
  >::: [
         ( "unrecognized character" >:: fun _ ->
           assert_scan "@"
             (Error (Errors.UnexpectedToken { line = 1; token = '@' })) );
         ( "error stops scanning" >:: fun _ ->
           assert_scan "(@"
             (Error (Errors.UnexpectedToken { line = 1; token = '@' })) );
       ]

let operators =
  "operators"
  >::: [
         ("bang" >:: fun _ -> assert_scan "!" (Ok [ Bang; EOF ]));
         ("bang equal" >:: fun _ -> assert_scan "!=" (Ok [ BangEqual; EOF ]));
         ("equal" >:: fun _ -> assert_scan "=" (Ok [ Equal; EOF ]));
         ("equal equal" >:: fun _ -> assert_scan "==" (Ok [ EqualEqual; EOF ]));
         ("less" >:: fun _ -> assert_scan "<" (Ok [ Less; EOF ]));
         ("less equal" >:: fun _ -> assert_scan "<=" (Ok [ LessEqual; EOF ]));
         ("greater" >:: fun _ -> assert_scan ">" (Ok [ Greater; EOF ]));
         ( "greater equal" >:: fun _ ->
           assert_scan ">=" (Ok [ GreaterEqual; EOF ]) );
         ("range" >:: fun _ -> assert_scan ".." (Ok [ Range; EOF ]));
       ]

let newlines =
  "newlines"
  >::: [
         ( "error on line 2" >:: fun _ ->
           assert_scan "\n@"
             (Error (Errors.UnexpectedToken { line = 2; token = '@' })) );
         ( "error on line 3" >:: fun _ ->
           assert_scan "\n\n@"
             (Error (Errors.UnexpectedToken { line = 3; token = '@' })) );
       ]

let comments =
  "comments"
  >::: [
         ("slash" >:: fun _ -> assert_scan "/" (Ok [ Slash; EOF ]));
         ("comment is ignored" >:: fun _ -> assert_scan "//" (Ok [ EOF ]));
         ( "comment with text is ignored" >:: fun _ ->
           assert_scan "// this is a comment" (Ok [ EOF ]) );
         ( "comment does not consume next line" >:: fun _ ->
           assert_scan "// comment\n(" (Ok [ LeftParen; EOF ]) );
       ]

let strings =
  "strings"
  >::: [
         ( "simple string" >:: fun _ ->
           assert_scan "\"hello\"" (Ok [ String "hello"; EOF ]) );
         ( "empty string literal" >:: fun _ ->
           assert_scan "\"\"" (Ok [ String ""; EOF ]) );
         ( "string in context" >:: fun _ ->
           assert_scan "(\"hello\")"
             (Ok [ LeftParen; String "hello"; RightParen; EOF ]) );
         ( "unterminated string" >:: fun _ ->
           assert_scan "\"hello"
             (Error (Errors.UnterminatedString { line = 1; partial = "hello" }))
         );
         ( "unterminated empty string" >:: fun _ ->
           assert_scan "\""
             (Error (Errors.UnterminatedString { line = 1; partial = "" })) );
         ( "unterminated string with spaces" >:: fun _ ->
           assert_scan "\"hello world"
             (Error
                (Errors.UnterminatedString { line = 1; partial = "hello world" }))
         );
         ( "unterminated string on second line" >:: fun _ ->
           assert_scan "\n\"hello"
             (Error (Errors.UnterminatedString { line = 2; partial = "hello" }))
         );
         ( "multiline string" >:: fun _ ->
           assert_scan "\"foo\nbar\"" (Ok [ String "foo\nbar"; EOF ]) );
         ( "multiline string updates line number" >:: fun _ ->
           assert_scan "\"foo\nbar\"\n@"
             (Error (Errors.UnexpectedToken { line = 3; token = '@' })) );
         ( "unterminated multiline string reports last line" >:: fun _ ->
           assert_scan "\"foo\nbar"
             (Error
                (Errors.UnterminatedString { line = 2; partial = "foo\nbar" }))
         );
       ]

let numbers =
  "numbers"
  >::: [
         ("integer" >:: fun _ -> assert_scan "123" (Ok [ Number 123.0; EOF ]));
         ("float" >:: fun _ -> assert_scan "3.14" (Ok [ Number 3.14; EOF ]));
         ( "negative integer" >:: fun _ ->
           assert_scan "-1" (Ok [ Minus; Number 1.0; EOF ]) );
         ( "negative float" >:: fun _ ->
           assert_scan "-1.5" (Ok [ Minus; Number 1.5; EOF ]) );
         ( "positive integer" >:: fun _ ->
           assert_scan "+42" (Ok [ Plus; Number 42.0; EOF ]) );
         ( "positive float" >:: fun _ ->
           assert_scan "+2.5" (Ok [ Plus; Number 2.5; EOF ]) );
         ( "range operator" >:: fun _ ->
           assert_scan "2..5" (Ok [ Number 2.; Range; Number 5.; EOF ]) );
         ( "invalid number" >:: fun _ ->
           assert_scan "1.2.3"
             (Error (Errors.InvalidNumber { line = 1; partial = "1.2.3" })) );
         ( "many dots" >:: fun _ ->
           assert_scan "1.2.3.4"
             (Error (Errors.InvalidNumber { line = 1; partial = "1.2.3.4" })) );
         ( "invalid number on second line" >:: fun _ ->
           assert_scan "\n1.2.3"
             (Error (Errors.InvalidNumber { line = 2; partial = "1.2.3" })) );
         ( "leading dot is a dot token not a number" >:: fun _ ->
           assert_scan ".123" (Ok [ Dot; Number 123.0; EOF ]) );
         ( "trailing dot" >:: fun _ ->
           assert_scan "123." (Ok [ Number 123.0; EOF ]) );
         ( "number followed by letters" >:: fun _ ->
           assert_scan "123dasd"
             (Error (Errors.UnexpectedToken { line = 1; token = 'd' })) );
       ]

let keywords =
  "keywords"
  >::: [
         ("and" >:: fun _ -> assert_scan "and" (Ok [ And; EOF ]));
         ("class" >:: fun _ -> assert_scan "class" (Ok [ Class; EOF ]));
         ("else" >:: fun _ -> assert_scan "else" (Ok [ Else; EOF ]));
         ("false" >:: fun _ -> assert_scan "false" (Ok [ False; EOF ]));
         ("for" >:: fun _ -> assert_scan "for" (Ok [ For; EOF ]));
         ("in" >:: fun _ -> assert_scan "in" (Ok [ In; EOF ]));
         ("fn" >:: fun _ -> assert_scan "fn" (Ok [ Fun; EOF ]));
         ("if" >:: fun _ -> assert_scan "if" (Ok [ If; EOF ]));
         ("nil" >:: fun _ -> assert_scan "nil" (Ok [ Nil; EOF ]));
         ("or" >:: fun _ -> assert_scan "or" (Ok [ Or; EOF ]));
         ("print" >:: fun _ -> assert_scan "print" (Ok [ Print; EOF ]));
         ("return" >:: fun _ -> assert_scan "return" (Ok [ Return; EOF ]));
         ("super" >:: fun _ -> assert_scan "super" (Ok [ Super; EOF ]));
         ("this" >:: fun _ -> assert_scan "this" (Ok [ This; EOF ]));
         ("true" >:: fun _ -> assert_scan "true" (Ok [ True; EOF ]));
         ("var" >:: fun _ -> assert_scan "var" (Ok [ Var; EOF ]));
         ( "identifier" >:: fun _ ->
           assert_scan "foo" (Ok [ Identifier "foo"; EOF ]) );
         ( "identifier with underscore" >:: fun _ ->
           assert_scan "foo_bar" (Ok [ Identifier "foo_bar"; EOF ]) );
         ( "keyword prefix is identifier" >:: fun _ ->
           assert_scan "andmore" (Ok [ Identifier "andmore"; EOF ]) );
       ]

let for_loop =
  "for loop"
  >::: [
         ( "ascending range header" >:: fun _ ->
           assert_scan "for var i in 1..2"
             (Ok
                [
                  For;
                  Var;
                  Identifier "i";
                  In;
                  Number 1.;
                  Range;
                  Number 2.;
                  EOF;
                ]) );
         ( "descending range header" >:: fun _ ->
           assert_scan "for var i in 10..4"
             (Ok
                [
                  For;
                  Var;
                  Identifier "i";
                  In;
                  Number 10.;
                  Range;
                  Number 4.;
                  EOF;
                ]) );
         ( "bare number header" >:: fun _ ->
           assert_scan "for var i in 5"
             (Ok [ For; Var; Identifier "i"; In; Number 5.; EOF ]) );
       ]

let assert_scan_lines (src : string) expected =
  let print l =
    match l with
    | Ok l ->
        List.fold_left
          (fun a { node; line } ->
            a ^ to_string node ^ "@" ^ string_of_int line ^ ", ")
          "[" l
        ^ "]"
    | Error e -> Errors.to_string e src
  in
  assert_equal ~printer:print expected (Scanner.scan src)

let line_numbers =
  "line numbers"
  >::: [
         ( "single token on line 1" >:: fun _ ->
           assert_scan_lines "("
             (Ok [ { node = LeftParen; line = 1 }; { node = EOF; line = 1 } ])
         );
         ( "token on line 2" >:: fun _ ->
           assert_scan_lines "\n("
             (Ok [ { node = LeftParen; line = 2 }; { node = EOF; line = 2 } ])
         );
         ( "tokens across lines" >:: fun _ ->
           assert_scan_lines "(\n)"
             (Ok
                [
                  { node = LeftParen; line = 1 };
                  { node = RightParen; line = 2 };
                  { node = EOF; line = 2 };
                ]) );
         ( "multiline string token tracks opening line" >:: fun _ ->
           assert_scan_lines "\"foo\nbar\""
             (Ok
                [
                  { node = String "foo\nbar"; line = 1 };
                  { node = EOF; line = 2 };
                ]) );
         ( "token after comment retains correct line" >:: fun _ ->
           assert_scan_lines "// comment\n("
             (Ok [ { node = LeftParen; line = 2 }; { node = EOF; line = 2 } ])
         );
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
         numbers;
         keywords;
         for_loop;
         line_numbers;
       ])

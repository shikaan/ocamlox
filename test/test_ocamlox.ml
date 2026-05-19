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
           assert_equal ~printer:print
             (Scanner.scan "()")
             (ok [ LeftParen; RightParen ]) );
         ( "mixed tokens" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "{,}")
             (ok [ LeftBrace; Comma; RightBrace ]) );
         ( "empty string" >:: fun _ ->
           assert_equal ~printer:print (Scanner.scan "") (ok []) );
       ]

let errors =
  "errors"
  >::: [
         ( "unrecognized character" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "@")
             (Error
                (Errors.UnexpectedTokenError
                   { linenr = 1; line = ""; msg = "unrecognized character" }))
         );
         ( "error stops scanning" >:: fun _ ->
           assert_equal ~printer:print
             (Scanner.scan "(@")
             (Error
                (Errors.UnexpectedTokenError
                   { linenr = 1; line = ""; msg = "unrecognized character" }))
         );
       ]

let () = run_test_tt_main (test_list [ single_char; multiple; errors ])

; Syntax highlighting queries for the ocamlox dialect of Lox.
; Consumed verbatim by Neovim, Helix, Zed, Emacs (treesit) and others.

; --- Keywords ---------------------------------------------------------------

[
  "fn"
  "var"
  "struct"
  "with"
] @keyword

[
  "if"
  "else"
] @keyword.conditional

[
  "for"
  "in"
] @keyword.repeat

"return" @keyword.return

"print" @keyword.directive

[
  "and"
  "or"
] @keyword.operator

; --- Literals ---------------------------------------------------------------

(number) @number
(string) @string
(boolean) @boolean
(nil) @constant.builtin
(comment) @comment @spell

; --- Operators & punctuation ------------------------------------------------

[
  "+" "-" "*" "/"
  "!" "!=" "==" "=" "<" "<=" ">" ">="
  "?" ".." "with"
] @operator

[ "(" ")" "{" "}" "#{" ] @punctuation.bracket

[ "," "." ":" ";" ] @punctuation.delimiter

; --- Identifiers ------------------------------------------------------------

; Struct names (declaration and instantiation) read as types.
(struct_declaration name: (identifier) @type)
(record_expression type: (identifier) @type)

; Functions.
(function_declaration name: (identifier) @function)
(call_expression function: (identifier) @function.call)

; Parameters and struct fields at declaration sites.
(parameters (identifier) @variable.parameter)
(struct_declaration field: (identifier) @property)

; Record field names and member access.
(field_initializer name: (identifier) @property)
(field_expression field: (identifier) @property)

; Everything else. Lower priority so that the specific captures above win in
; editors that resolve overlaps by last-defined-wins (Neovim); editors that use
; first-match-wins (Helix, Zed, the highlight crate) already prefer the
; specific patterns because they appear earlier in this file.
((identifier) @variable
  (#set! "priority" 95))

/**
 * @file Tree-sitter grammar for the ocamlox dialect of Lox.
 * @license MIT
 *
 * Mirrors the language defined in ../../lib/scanner.ml, ../../lib/token.ml and
 * the BNF in ../../README.md. The grammar is intentionally a touch more
 * permissive than the real parser where that keeps it small — for a syntax
 * highlighter, over-accepting is harmless. See README.md for the two known
 * deviations (bare trailing-dot numbers and comma/assignment precedence).
 */

// Precedence ladder, lowest to highest, matching the parser in lib/parser.ml.
const PREC = {
  comma: 1,
  assign: 2,
  or: 3,
  and: 4,
  ternary: 5,
  range: 6,
  equality: 7,
  comparison: 8,
  term: 9,
  factor: 10,
  unary: 11,
  postfix: 12,
};

module.exports = grammar({
  name: 'lox',

  word: $ => $.identifier,

  extras: $ => [/\s/, $.comment],

  rules: {
    source_file: $ => repeat($._declaration),

    // --- Declarations ---------------------------------------------------

    _declaration: $ => choice(
      $.function_declaration,
      $.variable_declaration,
      $.struct_declaration,
      $._statement,
    ),

    function_declaration: $ => seq(
      'fn',
      field('name', $.identifier),
      field('parameters', $.parameters),
      field('body', $.block),
    ),

    parameters: $ => seq(
      '(',
      optional(seq($.identifier, repeat(seq(',', $.identifier)))),
      ')',
    ),

    variable_declaration: $ => seq(
      'var',
      field('name', $.identifier),
      optional(seq('=', field('value', $.expression))),
      ';',
    ),

    struct_declaration: $ => seq(
      'struct',
      field('name', $.identifier),
      '{',
      optional(seq(
        field('field', $.identifier),
        repeat(seq(',', field('field', $.identifier))),
      )),
      '}',
    ),

    // --- Statements -----------------------------------------------------

    _statement: $ => choice(
      $.expression_statement,
      $.print_statement,
      $.return_statement,
      $.if_statement,
      $.for_statement,
      $.block,
    ),

    block: $ => seq('{', repeat($._declaration), '}'),

    expression_statement: $ => seq($.expression, ';'),

    print_statement: $ => seq('print', $.expression, ';'),

    return_statement: $ => seq('return', optional($.expression), ';'),

    if_statement: $ => seq(
      'if',
      field('condition', $.expression),
      field('consequence', $.block),
      optional(seq('else', field('alternative', $.block))),
    ),

    for_statement: $ => seq(
      'for',
      choice(
        field('condition', $.expression),
        seq('var', field('variable', $.identifier), 'in', field('range', $.expression)),
      ),
      field('body', $.block),
    ),

    // --- Expressions ----------------------------------------------------

    // `expression` is the comma-inclusive top level (statement positions and
    // grouping). Everything else uses `_expression` (assignment level down),
    // so commas only act as separators inside argument and field lists.
    expression: $ => choice($._expression, $.comma_expression),

    comma_expression: $ => prec.left(PREC.comma, seq(
      field('left', $.expression),
      ',',
      field('right', $._expression),
    )),

    _expression: $ => choice(
      $.assignment_expression,
      $.ternary_expression,
      $.binary_expression,
      $.unary_expression,
      $.call_expression,
      $.field_expression,
      $.record_expression,
      $.update_expression,
      $.parenthesized_expression,
      $.identifier,
      $.number,
      $.string,
      $.boolean,
      $.nil,
    ),

    assignment_expression: $ => prec.right(PREC.assign, seq(
      field('left', $.identifier),
      '=',
      field('right', $._expression),
    )),

    ternary_expression: $ => prec.right(PREC.ternary, seq(
      field('condition', $._expression),
      '?',
      field('consequence', $._expression),
      ':',
      field('alternative', $._expression),
    )),

    binary_expression: $ => {
      const table = [
        ['or', PREC.or],
        ['and', PREC.and],
        ['..', PREC.range],
        ['==', PREC.equality],
        ['!=', PREC.equality],
        ['<', PREC.comparison],
        ['<=', PREC.comparison],
        ['>', PREC.comparison],
        ['>=', PREC.comparison],
        ['+', PREC.term],
        ['-', PREC.term],
        ['*', PREC.factor],
        ['/', PREC.factor],
      ];
      return choice(...table.map(([op, p]) => prec.left(p, seq(
        field('left', $._expression),
        field('operator', op),
        field('right', $._expression),
      ))));
    },

    unary_expression: $ => prec.right(PREC.unary, seq(
      field('operator', choice('!', '-')),
      field('operand', $._expression),
    )),

    call_expression: $ => prec.left(PREC.postfix, seq(
      field('function', $._expression),
      field('arguments', $.arguments),
    )),

    arguments: $ => seq(
      '(',
      optional(seq($._expression, repeat(seq(',', $._expression)))),
      ')',
    ),

    field_expression: $ => prec.left(PREC.postfix, seq(
      field('object', $._expression),
      '.',
      field('field', $.identifier),
    )),

    record_expression: $ => prec.left(PREC.postfix, seq(
      field('type', $._expression),
      field('body', $.record_literal),
    )),

    update_expression: $ => prec.left(PREC.postfix, seq(
      field('record', $._expression),
      'with',
      field('body', $.record_literal),
    )),

    record_literal: $ => seq(
      '#{',
      optional(seq($.field_initializer, repeat(seq(',', $.field_initializer)))),
      '}',
    ),

    field_initializer: $ => seq(
      field('name', $.identifier),
      ':',
      field('value', $._expression),
    ),

    parenthesized_expression: $ => seq('(', $.expression, ')'),

    // --- Literals -------------------------------------------------------

    // No trailing-dot literals (`123.`): the regex stops before `.` so that
    // `2..5` lexes as `2 .. 5`, matching the OCaml scanner's lookahead.
    number: _ => /\d+(\.\d+)?/,

    // Strings have no escape sequences and may span multiple lines.
    string: _ => /"[^"]*"/,

    boolean: _ => choice('true', 'false'),

    nil: _ => 'nil',

    identifier: _ => /[a-zA-Z_][a-zA-Z0-9_]*/,

    comment: _ => token(seq('//', /[^\n]*/)),
  },
});

const operatorTail = "[!$%&*+\\-/:?@^|~<=>]+";
const operatorStart = "[$%*+\\-/:<=@^|~]";
const operatorPattern = new RegExp(`${operatorStart}${operatorTail}`);
const pipeOperator = new RegExp(`\\|${operatorTail}`);
const compareOperator = new RegExp(`[=<>$]${operatorTail}`);
const consOperator = new RegExp(`[:@]${operatorTail}`);
const addOperator = new RegExp(`[+\\-^~]${operatorTail}`);
const mulOperator = new RegExp(`[*\\/%]${operatorTail}`);

module.exports = grammar({
  name: "yack",

  externals: ($) => [$.comment],

  extras: ($) => [/\s/, $.comment],

  word: ($) => $.identifier,

  conflicts: ($) => [
    [$.borrow_type],
    [$.qualified_identifier, $.primary_expression],
    [$.qualified_identifier, $.primary_expression, $.qualified_constructor],
    [$.case_branch, $.binary_expression],
    [$.type, $.function_type],
    [$.lambda_parameter_list, $.unit_expression],
    [$.lambda_parameter, $.primary_expression],
    [$.lambda_expression, $.primary_expression],
    [$.primary_expression, $.pattern],
    [$.primary_expression, $.variable_pattern],
    [$.record_expression, $.record_pattern],
    [$.list_expression, $.list_pattern],
    [$.lambda_parameter, $.primary_expression, $.variable_pattern],
  ],

  rules: {
    source_file: ($) => repeat($._declaration),

    _declaration: ($) =>
      choice(
        $.import_declaration,
        $.function_declaration,
        $.extern_declaration,
        $.extern_type_declaration,
        $.type_declaration,
        $.datatype_declaration,
      ),

    import_declaration: ($) =>
      seq(
        "import",
        field("module", $.module_path),
        optional($.import_list),
        optional(seq("as", field("alias", $.identifier))),
      ),

    module_path: ($) =>
      seq($.identifier, repeat(seq("/", $.identifier))),

    import_list: ($) =>
      seq(
        ".",
        "{",
        optional(seq($.import_item, repeat(seq(",", $.import_item)))),
        "}",
      ),

    import_item: ($) =>
      choice(
        seq("type", field("name", $.identifier), optional(seq("as", field("alias", $.identifier)))),
        seq(
          field("name", choice($.identifier, $.operator_name)),
          optional(seq("as", field("alias", choice($.identifier, $.operator_name)))),
        ),
      ),

    function_declaration: ($) =>
      seq(
        "fun",
        field("name", choice($.identifier, $.operator_name)),
        field("parameters", $.parameter_list),
        optional(seq(":", field("return", $.type))),
        "=",
        field("body", $.expression),
        repeat($.attribute),
      ),

    extern_declaration: ($) =>
      seq(
        "extern",
        "fun",
        field("name", choice($.identifier, $.operator_name)),
        field("parameters", $.parameter_list),
        optional(seq(":", field("return", $.type))),
        "=",
        field("symbol", $.string),
        optional(seq("from", field("library", $.string))),
      ),

    extern_type_declaration: ($) =>
      seq(
        "extern",
        "type",
        field("name", $.identifier),
      ),

    parameter_list: ($) =>
      seq(
        "(",
        optional(seq($.parameter, repeat(seq(",", $.parameter)))),
        ")",
      ),

    parameter: ($) =>
      seq(
        field("pattern", $.pattern),
        optional(seq(":", field("type", $.type))),
      ),

    type_declaration: ($) =>
      seq(
        "type",
        optional(field("parameters", $.type_parameters)),
        field("name", $.identifier),
        optional(seq(":", $.property)),
        "=",
        field("body", $.type),
        repeat($.attribute),
      ),

    property: ($) => choice("Copy", "Affine", "Linear"),

    record_type: ($) =>
      seq(
        "{",
        optional(seq($.field_declaration, repeat(seq(",", $.field_declaration)))),
        "}",
      ),

    field_declaration: ($) =>
      seq(
        field("name", $.identifier),
        ":",
        field("type", $.type),
      ),

    datatype_declaration: ($) =>
      seq(
        "datatype",
        optional(field("parameters", $.type_parameters)),
        field("name", $.identifier),
        optional(seq(":", $.property)),
        "=",
        field("first", $.constructor_declaration),
        repeat(seq("|", $.constructor_declaration)),
        repeat($.attribute),
      ),

    extension_point: ($) =>
      seq(
        "[%",
        field("name", $.identifier),
        field("payload", optional($.extension_payload)),
        "]",
      ),

    attribute: ($) =>
      seq(
        "[@@",
        field("name", $.identifier),
        field("payload", optional($.extension_payload)),
        "]",
      ),

    extension_payload: ($) =>
      token(
        repeat(
          choice(
            /"([^"\\]|\\.)*"/,
            /\[[^\]]*\]/,
            /[^\[\]"]+/,
          ),
        ),
      ),

    type_parameters: ($) =>
      choice(
        $.type_variable,
        seq($.type_variable, repeat1($.type_variable)),
        seq(
          "(",
          seq($.type_variable, repeat(seq(",", $.type_variable))),
          ")",
        ),
      ),

    constructor_declaration: ($) =>
      seq(
        field("name", $.constructor),
        optional(seq("of", field("type", $.type))),
      ),

    type: ($) => choice($.function_type, $._tuple_type),

    function_type: ($) =>
      prec.right(
        seq(
          field("parameters", $._tuple_type),
          "->",
          field("result", $.type),
        ),
      ),

    _tuple_type: ($) =>
      prec.left(
        seq($._application_type, repeat(seq("*", $._application_type))),
      ),

    _application_type: ($) =>
      prec.left(
        seq($._atomic_type, repeat($._atomic_type)),
      ),

    _atomic_type: ($) =>
      choice(
        $.primitive_type,
        $.qualified_type,
        $.type_identifier,
        $.type_variable,
        $.borrow_type,
        $.consume_type,
        $.parenthesized_type,
        $.record_type,
      ),

    consume_type: ($) =>
      prec.right(
        seq(choice("consume", "!", "@"), field("inner", $._application_type)),
      ),

    primitive_type: ($) =>
      choice(
        "int",
        "int1",
        "int2",
        "int4",
        "int8",
        "int16",
        "int32",
        "int64",
        "float",
        "float32",
        "float64",
        "bool",
        "unit",
        "token",
        "resource",
        "string",
      ),

    type_identifier: ($) => $.identifier,

    qualified_type: ($) =>
      seq($.identifier, ".", choice($.identifier, $.constructor)),

    type_variable: ($) =>
      token(seq(choice("''", "'"), /[A-Za-z_][A-Za-z0-9_']*/)),

    borrow_type: ($) =>
      seq(
        choice("borrow", "&"),
        optional("mut"),
        field("inner", $.type),
        optional(seq("from", choice($.integer, $.identifier))),
      ),

    parenthesized_type: ($) =>
      seq(
        "(",
        $.type,
        repeat(seq(",", $.type)),
        ")",
      ),

    expression: ($) =>
      choice(
        $.let_expression,
        $.arena_expression,
        $.if_expression,
        $.case_expression,
        $.lambda_expression,
        $.borrow_expression,
        $.binary_expression,
        $.unary_expression,
        $.qualified_call_expression,
        $.postfix_expression,
        $.try_expression,
        $.try_else_expression,
        $.primary_expression,
      ),

    qualified_identifier: ($) =>
      seq($.identifier, repeat1(seq(".", $.identifier))),

    qualified_call_expression: ($) =>
      prec.dynamic(
        2,
        prec.left(
          5,
          seq(
            field("function", $.qualified_identifier),
            field("arguments", $.implicit_arguments),
          ),
        ),
      ),

    implicit_arguments: ($) => repeat1($.postfix_expression),

    let_expression: ($) =>
      prec.left(
        -1,
        seq(
          choice(
            seq("let", repeat1($._binding)),
            seq($.value_binding, repeat($._binding)),
          ),
          "in",
          field("body", $.expression),
          optional("end"),
        ),
      ),

    arena_expression: ($) =>
      prec.left(
        -1,
        seq(
          "arena",
          repeat1($._binding),
          "in",
          field("body", $.expression),
          optional("end"),
        ),
      ),

    _binding: ($) => choice($.value_binding, $.function_binding, $.guard_binding),

    guard_binding: ($) =>
      choice($.guard_pattern, $.guard_condition),

    guard_condition: ($) =>
      seq(
        "guard",
        field("condition", $.expression),
        "else",
        field("fallback", $.expression),
      ),

    guard_pattern: ($) =>
      seq(
        "guard",
        field("pattern", $.pattern),
        "<-",
        field("value", $.expression),
        "else",
        field("fallback", $.expression),
      ),

    lambda_expression: ($) =>
      prec.right(
        seq(
          field(
            "parameters",
            choice($.identifier, $.lambda_parameter_list),
          ),
          "=>",
          field("body", $.expression),
        ),
      ),

    lambda_parameter_list: ($) =>
      seq(
        "(",
        optional(seq($.lambda_parameter, repeat(seq(",", $.lambda_parameter)))),
        ")",
      ),

    lambda_parameter: ($) =>
      seq(
        field("name", $.identifier),
        optional(seq(":", field("type", $.type))),
      ),

    value_binding: ($) =>
      seq(
        "val",
        field("pattern", $.pattern),
        optional(seq(":", field("type", $.type))),
        "=",
        field("value", $.expression),
      ),

    function_binding: ($) =>
      seq(
        "fun",
        field("name", choice($.identifier, $.operator_name)),
        field("parameters", $.parameter_list),
        optional(seq(":", field("return", $.type))),
        "=",
        field("body", $.expression),
      ),

    if_expression: ($) =>
      prec.right(
        seq(
          "if",
          field("condition", $.expression),
          "then",
          field("consequence", $.expression),
          "else",
          field("alternative", $.expression),
        ),
      ),

    case_expression: ($) =>
      prec.right(
        seq(
          "case",
          field("value", $.expression),
          "of",
          $.case_branch,
          repeat(seq("|", $.case_branch)),
        ),
      ),

    case_branch: ($) =>
      seq(

        field("pattern", seq($.pattern, repeat(seq("|", $.pattern)))),
        optional(seq("if", field("guard", $.expression))),
        "=>",
        field("body", $.expression),
      ),

    borrow_expression: ($) =>
      prec(11, seq(choice("borrow", "&"), optional("mut"), field("value", $.postfix_expression))),

    binary_expression: ($) => {

      const level = (precedence, assoc, operators) =>
        (assoc === "right" ? prec.right : prec.left)(
          precedence,
          seq(
            field("left", $.expression),
            field("operator", choice(...operators)),
            field("right", $.expression),
          ),
        );
      return choice(
        level(0, "left", ["|>", pipeOperator]),
        level(1, "left", ["||", "orelse"]),
        level(2, "left", ["&&", "andalso"]),
        level(3, "left", ["=", "<>", "<", "<=", ">", ">=", compareOperator]),
        level(4, "right", ["::", consOperator]),
        level(5, "left", ["lor"]),
        level(6, "left", ["lxor"]),
        level(7, "left", ["land"]),
        level(8, "left", ["lsl", "lsr", "asr"]),
        level(9, "left", ["+", "-", "^", addOperator]),
        level(10, "left", ["*", "/", "%", mulOperator]),
      );
    },

    unary_expression: ($) =>
      prec(11, seq("-", field("operand", $.expression))),

    postfix_expression: ($) =>
      prec.left(
        12,
        seq(
          field("value", $.primary_expression),
          repeat(
            choice(
              seq(".", field("field", $.identifier)),
              seq(".", field("index", $.integer)),
            ),
          ),
          optional(field("arguments", $.arguments)),
        ),
      ),

    try_expression: ($) =>
      prec.left(
        12,
        seq(
          field("value", $.postfix_expression),
          "?",
        ),
      ),

    try_else_expression: ($) =>
      prec.left(
        1,
        seq(
          field("value", $.expression),
          "?:",
          choice(
            seq(
              field("binding", choice($.identifier, $.wildcard)),
              "=>",
              field("fallback", $.expression),
            ),
            field("fallback", $.expression),
          ),
        ),
      ),

    primary_expression: ($) =>
      choice(
        $.integer,
        $.float,
        $.string,
        $.boolean,
        $.extension_point,
        $.unit_expression,
        $.record_expression,
        $.record_update,
        $.list_expression,
        $.identifier,
        $.operator_name,
        $.parenthesized_expression,
        $.tuple_expression,
      ),

    unit_expression: ($) => seq("(", ")"),

    parenthesized_expression: ($) =>
      seq("(", field("value", $.expression), ")"),

    tuple_expression: ($) =>
      seq(
        "(",
        field("first", $.expression),
        ",",
        field("second", $.expression),
        repeat(seq(",", $._expression_element)),
        ")",
      ),

    _expression_element: ($) => $.expression,

    record_expression: ($) =>
      seq(
        "{",
        optional(seq($.record_field, repeat(seq(",", $.record_field)))),
        "}",
      ),

    record_field: ($) =>
      seq(
        field("name", $.identifier),
        "=",
        field("value", $.expression),
      ),

    record_update: ($) =>
      seq(
        "{",
        field("base", $.postfix_expression),
        "with",
        field("field", $.record_field),
        repeat(seq(",", $.record_field)),
        "}",
      ),

    list_expression: ($) =>
      seq(
        "[",
        optional(
          seq(
            $.expression,
            repeat(seq(",", $.expression)),
            optional(","),
          ),
        ),
        "]",
      ),

    arguments: ($) =>
      seq(
        "(",
        optional(seq($.expression, repeat(seq(",", $.expression)))),
        ")",
      ),

    integer: ($) => /\d+/,

    float: ($) => /\d+\.\d+([eE][+-]?\d+)?/,

    string: ($) =>
      seq(
        '"',
        repeat(
          choice(
            $.interpolation,
            token.immediate(/[^"\\$]+/),
            token.immediate(/\\./),
            token.immediate("$"),
          ),
        ),
        '"',
      ),

    interpolation: ($) =>
      seq(
        token.immediate("${"),
        field("value", $.expression),
        "}",
      ),

    boolean: ($) => choice("true", "false"),

    pattern: ($) =>
      choice(
        $.wildcard,
        $.integer,
        $.boolean,
        $.string_pattern,
        $.bytes_pattern,
        $.variable_pattern,
        $.constructor_pattern,
        $.cons_pattern,
        $.tuple_pattern,
        $.list_pattern,
        $.parenthesized_pattern,
        $.record_pattern,
      ),

    cons_pattern: ($) =>
      prec.right(
        2,
        seq(
          field("head", $.pattern),
          "::",
          field("tail", $.pattern),
        ),
      ),

    wildcard: ($) => "_",

    string_pattern: ($) =>
      prec.right(
        2,
        seq(
          field("literal", $.string),
          optional(seq("^", field("rest", $.pattern))),
        ),
      ),

    bytes_pattern: ($) =>
      choice(

        token(prec(2, "<<>>")),
        seq(
        "<<",
        optional(
          seq(
            $._bytes_segment,
            repeat(seq(",", $._bytes_segment)),
            optional(seq(",", field("rest", $.pattern))),
          ),
        ),
        ">>",
        ),
      ),

    _bytes_segment: ($) => prec(1, choice($.integer, $.string)),

    variable_pattern: ($) => $.identifier,

    constructor_pattern: ($) =>
      prec(1, seq(
        choice($.constructor, $.qualified_constructor),
        optional(field("argument", $.pattern)),
      )),

    qualified_constructor: ($) =>
      seq(choice($.identifier, $.constructor), ".", $.constructor),

    tuple_pattern: ($) =>
      seq(
        "(",
        field("first", $.pattern),
        ",",
        field("second", $.pattern),
        repeat(seq(",", $._pattern_element)),
        ")",
      ),

    _pattern_element: ($) => $.pattern,

    parenthesized_pattern: ($) =>
      seq("(", field("value", $.pattern), ")"),

    list_pattern: ($) =>
      seq(
        "[",
        optional(
          seq(
            $.pattern,
            repeat(seq(",", $.pattern)),
            optional(","),
          ),
        ),
        "]",
      ),

    record_pattern: ($) =>
      seq(
        "{",
        optional(seq($.record_pattern_field, repeat(seq(",", $.record_pattern_field)))),
        "}",
      ),

    record_pattern_field: ($) =>
      seq(
        field("name", $.identifier),
        "=",
        field("value", $.pattern),
      ),

    identifier: ($) => /[A-Za-z_][A-Za-z0-9_']*/,

    operator: ($) => token(operatorPattern),

    operator_name: ($) => seq("(", field("operator", $.operator), ")"),

    constructor: ($) => token(prec(1, /[A-Z][A-Za-z0-9_']*/)),

    comment: ($) => token(seq("(*", /[^*]*\*+([^*)][^*]*\*+)*/, ")")),
  },
});

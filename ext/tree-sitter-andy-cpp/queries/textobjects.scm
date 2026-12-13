; Text objects, in nvim-treesitter-textobjects' names: `@<object>.outer` is
; all of an object, `@<object>.inner` what's inside it.

; functions, lambdas included
(function_definition) @function.outer

(function_definition
  body: (block
    "{"
    _+ @function.inner
    "}"))

(function_definition
  "=>"
  body: (_) @function.inner)

; structs
(struct_definition) @class.outer

(struct_definition
  "{"
  _+ @class.inner
  "}")

; conditionals
(if_expression) @conditional.outer

(if_expression
  consequence: (block
    "{"
    _+ @conditional.inner
    "}"))

(if_expression
  alternative: (block
    "{"
    _+ @conditional.inner
    "}"))

(if_expression
  condition: (_) @conditional.inner)

; loops
(while_expression
  body: (block
    "{"
    _+ @loop.inner
    "}")) @loop.outer

(for_expression
  body: (block
    "{"
    _+ @loop.inner
    "}")) @loop.outer

; blocks
(block
  (_)* @block.inner) @block.outer

; calls
(call) @call.outer

(call
  arguments: (arguments
    "("
    _+ @call.inner
    ")"))

; returns
(return_expression
  (_)? @return.inner) @return.outer

; comments
(comment) @comment.outer

; assignments
(variable_declaration) @assignment.outer

; parameters, arguments, type parameters and arguments, struct fields:
; around one, the comma before it, or for the first the comma after it
(parameters
  "," @parameter.outer
  .
  (parameter) @parameter.inner @parameter.outer)

(parameters
  .
  (parameter) @parameter.inner @parameter.outer
  .
  ","? @parameter.outer)

(arguments
  "," @parameter.outer
  .
  (_) @parameter.inner @parameter.outer)

(arguments
  .
  (_) @parameter.inner @parameter.outer
  .
  ","? @parameter.outer)

(type_parameters
  "," @parameter.outer
  .
  (_) @parameter.inner @parameter.outer)

(type_parameters
  .
  (_) @parameter.inner @parameter.outer
  .
  ","? @parameter.outer)

(type_arguments
  "," @parameter.outer
  .
  (_) @parameter.inner @parameter.outer)

(type_arguments
  .
  (_) @parameter.inner @parameter.outer
  .
  ","? @parameter.outer)

(struct_definition
  "," @parameter.outer
  .
  (struct_field) @parameter.inner @parameter.outer)

(struct_definition
  name: (_)
  .
  (struct_field) @parameter.inner @parameter.outer
  .
  ","? @parameter.outer)

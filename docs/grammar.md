# Andy Programming Language Grammar

This document describes the syntax of the Andy programming language using Extended Backus–Naur Form (EBNF).

The grammar is organized into lexical elements, program structure, declarations, statements, control flow, and expressions. It describes syntax only; type checking, scope rules, and other semantic constraints are described separately by the compiler.

## EBNF

```ebnf
(* ====================================================== *)
(*          Andy Programming Language EBNF                *)
(* ====================================================== *)

(* --- 1. Lexical Elements --- *)

letter        = "A" | ... | "Z" | "a" | ... | "z" ;

digit         = "0" | ... | "9" ;

identifier    = letter { letter | digit | "_" } ;

integer       = digit { digit } ;

float         = digit { digit } "." digit { digit } ;

number        = float | integer ;

string-lit    = '"' { printable-character - '"' } '"' ;

comment       = "//" { any-character - newline } [ newline ] ;


(* --- 2. Program Structure --- *)

program       = "program" identifier block "." ;

block         = [ constant-declarations ]
                { variable-declaration }
                { function-declaration }
                compound-statement ;


(* --- 3. Declarations --- *)

constant-declarations =
                "const" typed-const { "," typed-const } ";" ;

typed-const   = type identifier "=" literal ;

variable-declaration =
                type var-list ";" ;

var-list      = var-decl { "," var-decl } ;

var-decl      = identifier [ "[" integer "]" ] ;

type          = "int" | "float" | "str" ;

literal       = number | string-lit ;


(* --- 4. Functions --- *)

function-declaration =
                "fun" identifier "(" [ parameter-list ] ")"
                ":" return-type
                function-body ;

return-type   = type | "void" ;

function-body = { variable-declaration }
                compound-statement ;

parameter-list =
                parameter { "," parameter } ;

parameter     = type identifier ;


(* --- 5. Statements --- *)

statement     = assignment
              | call
              | compound-statement
              | if-statement
              | while-statement
              | for-statement
              | switch-statement
              | break-statement
              | return-statement
              | read-statement
              | write-statement
              | writeln-statement ;

assignment    = variable-reference ":=" expression ";" ;

function-call = identifier "(" [ argument-list ] ")" ;

call          = function-call ";" ;

argument-list = expression { "," expression } ;

compound-statement =
                "begin" statement { statement } "end" ;

break-statement =
                "break" ";" ;

return-statement =
                "return" [ expression ] ";" ;

read-statement =
                "read" variable-reference ";" ;

write-statement =
                "write" expression ";" ;

writeln-statement =
                "writeNL" ";" ;

variable-reference =
                identifier [ "[" expression "]" ] ;


(* --- 6. Flow Control --- *)

if-statement  = "if" condition "then" statement
                [ "else" statement ] ;

while-statement =
                "while" condition "do" statement ;

for-statement =
                "for" identifier ":=" expression ";"
                condition ";"
                for-assignment "do"
                statement ;

for-assignment =
                variable-reference ":=" expression ;

switch-statement =
                "switch" "(" expression ")"
                case-clause { case-clause }
                [ default-clause ]
                "end" ";" ;

case-clause   = "case" integer ":" statement { statement } ;

default-clause =
                "default" ":" statement { statement } ;


(* --- 7. Conditions --- *)

condition     = expression ;


(* --- 8. Expressions --- *)

expression    = logical-term { ("or" | "xor") logical-term } ;

logical-term  = logical-factor { "and" logical-factor } ;

logical-factor =
                simple-expression [ relop simple-expression ] ;

relop         = "=" | "#" | "<" | "<=" | ">" | ">=" ;

simple-expression =
                term { ("+" | "-") term } ;

term          = factor { ("*" | "/" | "%") factor } ;

factor        = variable-reference
              | function-call
              | number
              | string-lit
              | "(" expression ")"
              | ("+" | "-") factor ;
```

## Language Design Notes

The following notes document aspects of the language that are important for understanding its syntax and behavior. They also identify areas that may warrant future consideration.

### Lexical Conventions

The current grammar establishes the following:

- Identifiers begin with an alphabetic character.
- Identifiers may contain letters, digits, and underscores.
- Integer and floating-point numbers use decimal notation.
- Strings are enclosed in double quotes.
- Single-line comments begin with `//`.
- Identifiers and keywords are case-sensitive.
- Function keywords are reserved.
- All strings are ASCII
- Escape sequences inside strings are not yet supported

### Declarations

Declarations follow a deliberate ordering:

1. Optional constant declarations.
2. Zero or more variable declarations.
3. Zero or more function declarations.
4. The program's compound statement.

Function-local variable declarations must appear before the function's compound statement.

### Functions

Functions have explicitly declared return types. Supported return types are `int`, `float`, `str`, and `void`.

Functions may have zero or more parameters.

### Arrays

Array support in Andylang is very primitive at this point.

Arrays are declared with a fixed size:

```text
int values[10];
```

Array elements are accessed using an index:

```text
values[index]
```
### Control Flow

Andy currently supports:

- `if` / `else`
- `while`
- `for`
- `switch`
- `break`

The `for` statement has an initialization expression, a condition, and an update assignment:

```text
for index := 0; index < 10; index := index + 1 do
    write index;
```

The initialization and update clauses use different grammar productions. The initialization target is a simple identifier, while the update target may be an indexed variable reference.

A `switch` statement contains one or more `case` clauses and an optional `default` clause.

Case labels are integer constants.

A case body extends until the next `case`, `default`, or terminating `end` keyword. The behavior of `break` and whether case execution falls through should be documented as part of the language semantics.

### Expressions and Operator Precedence

The grammar establishes the following operator precedence, from lowest to highest:

| Precedence | Operators |
|---|---|
| 1 | `or`, `xor` |
| 2 | `and` |
| 3 | `=`, `#`, `<`, `<=`, `>`, `>=` |
| 4 | `+`, `-` |
| 5 | `*`, `/`, `%` |
| 6 | Unary `+`, `-` |

Operators at the same level are evaluated left to right, except relational operators, which are non-associative in the grammar.

Parentheses may be used to override normal precedence.

The grammar permits expressions as conditions. Semantic analysis determines which expression types are valid in logical and conditional contexts.

### Semantic Constraints

- Variables and functions must be declared before use, according to the language's declaration and scope rules.
- Function calls must have the correct number and types of arguments.
- Return expressions must match the declared function return type.
- Non-void functions must return appropriate values.
- A `break` may only appear within a loop or switch statement.
- Array indexing must satisfy the language's type and bounds rules.
- Arithmetic and logical operators must receive compatible operand types.


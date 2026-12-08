# ANDY - Andy's PL/0+ Compiler Written in Common Lisp

This project is an implementation of a **ALGOL-like compiler** written in **Common Lisp**.
The goal is to study compiler construction by implementing and extending Wirth’s
classic PL/0 language into a fully functioning general purpose procedural
programming language.

## About PL/0

PL/0 is a small teaching language introduced by Niklaus Wirth in *Algorithms + Data Structures = Programs* (1976).

It has:
- Constants, variables, and procedures
- Arithmetic expressions and conditions
- Control flow with `if` and `while`
- Structured blocks using `begin ... end`

It is deliberately minimal, making it ideal for educational compiler projects.

## Updates
The language has been updated with:
  - C-style line comments (//).
  - 32-bit integer types.
  - 64-bit floating point numbers.
  - Immutable ASCII strings.
  - if-then-else statements.
  - switch-case-default statements.
  - c-style for loops.
  - Logical operators: and, or, xor
  - write and writeNL statements.
  - read statement.
  - Loop break statements (break from while and switch).
  - Functions with return types and parameters.
  - Fixed-length arrays.
  - Basic floating point mathematical operations.
  - Simple terminal formatting commands.

  The language is structured, procedural, strongly-typed, and generally
  algol-like.  It is unintentionally evolving towards becomming more "c-like" in each new release.
  
### Example Program

```pl0
// What is the smallest number that can be divided by
// each number from 1 to 10, without remainder. 

const int inf = 1000000;	// Do not "infinite loop"

int i, n, result, continue;

begin
   n := 10;			// Number to investigate
   continue := 1;		// OuterLoop continuation state
   while n < inf and continue = 1 do
      begin
         n := n + 1;		// OuterLoop iter index
         result := 1;		// Innerloop continuation
         i := 2;		// InnerLoop index
         while result = 1 and i <= 10 do
	    begin
	       if n % i # 0 then
	          result := 0;
	       i := i + 1;	// InnerLoop iteration
            end
   if result = 1 then		// Bail, if answer found
      continue := 0;
   end
   write n;
end.
```

## Project Structure

```text

.
├── README.md
├── LICENSE
├── project-notes.org
├── package.lisp
├── andy.asd
├── build.sh
├── docs
│   ├── archive.org
│   └── grammar.md
├── editors
│   └── emacs
│       ├── andy-mode.el
│       └── README.md
├── examples
│   ├── bmi
│   ├── convert
│   ├── craps
│   ├── crapStats
│   ├── fizzbuzz
│   ├── orm
│   └── pi
├── img
├── runtime
│   ├── c
│   │   ├── makefile
│   │   ├── inc
│   │   │   ├── andy.h
│   │   │   ├── andy_arena.h
│   │   │   ├── andy_console.h
│   │   │   ├── andy_error.h
│   │   │   ├── andy_io.h
│   │   │   ├── andy_math.h
│   │   │   ├── andy_random.h
│   │   │   ├── andy_runtime.h
│   │   │   ├── andy_types.h
│   │   ├── pc
│   │   │   ├── andy_runtime.pc
│   │   │   └── andy_runtime.pc.in
│   │   ├── src
│   │   │   ├── andy_arena.c
│   │   │   ├── andy_console.c
│   │   │   ├── andy_error.c
│   │   │   ├── andy_io.c
│   │   │   ├── andy_math.c
│   │   │   ├── andy_random.c
│   │   │   ├── andy_runtime.c
│   │   └── tests
│   │       └── runtime_test.c
└── src
    ├── main.lisp
    ├── ast.lisp
    ├── builtin.lisp
	├── lexer.lisp	
    ├── parser.lisp
	├── analyzer.lisp
    ├── c-emitter.lisp
    ├── runtime.lisp

```

## Getting Started

### Requirements
- Common Lisp implementation (tested with **SBCL** and **CCL**)
- [Quicklisp](https://www.quicklisp.org/) package manager
- [SLIME](https://common-lisp.net/project/slime/) for Emacs integration (recommended)
- [CLANG](https://clang.llvm.org/) a c compiler 

### Building the Project

Clone the repository:

```bash
git clone https://github.com/asuttles/andy.git
cd andy
```

Try out the compiler from CL REPL

```lisp
(ql:quickload :andy)
(andy.main::compile-andy-to-c "./examples/convert/convert.andy")
```

Build the andyc compiler
```sh
./build.sh
```

Compile andyc files
```sh
andyc -t c -o example example.c 
```

## Example Output
![ANDY -> C](./img/screenshot3.png "Example Compilation")

## References

Niklaus Wirth, Algorithms + Data Structures = Programs, 1976

## More Information

For more information about the project, see [Project Notes](./project-notes.org).

## License
MIT License. See [LICENSE](./LICENSE) for details.

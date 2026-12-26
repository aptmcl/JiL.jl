# News

## JiL 0.2.0

This is the first tagged version of JiL. The changes are relative to the last version of 2025, commit `83b2e2a`,
which had the version number 0.1.0. JiL needs Julia 1.12 or later.

### Breaking changes

Syntax:

- Strings have the escape sequences of Julia, e.g., `"\n"` and `"\""`. Before, a backslash was an ordinary character,
  so strings with paths or regular expressions need `\\`. Invalid sequences, e.g., `"\d"`, are errors.
- Mismatched brackets, unknown `#` syntax and unknown character names are errors.
- In files that mix Julia and JiL, a `;` after a JiL form starts a comment, and a line that starts with `;`, `'(`,
  `` `( `` or `#|` with a matching `|#` is JiL, unless it is inside a Julia statement.
- `#i` gives an inexact number, instead of being ignored, and `e` is a digit in `#x1e5`.
- `Meta.parse` always reads Julia, even when the text starts with an open parenthesis. To read JiL, use
  `Meta.parseall` or `include_string`.

Names:

- The macros of JiL, e.g., `cond`, `when` or `defclass`, are no longer exported, but are available in all JiL forms.
- `floor`, `round`, `truncate`, `display` and `values` are no longer exported. Julia code uses the ones of Julia, and
  JiL forms use the ones of JiL. Before, most uses of these names were errors, because they were ambiguous.
- `tojulia`, `debug_lisp_to_julia`, `call_next_method`, `set_instance_proc!` and `@tojulia_toplevel_wrapper` are no
  longer exported, and `isapplicable` was removed. To see the generated code, use `JiL.debug_lisp_to_julia[] = true`.
- It is an error to define a function, macro or struct with the name of a special form, e.g., `if`. The README has the
  exceptions.
- It is an error to assign a variable of JiL, as in `(set! car 3)`. Use `(def car 3)` to define another one.

Definitions and macros:

- A definition in a body is always local to that body. Before, it could change a variable of an enclosing function.
  Thus, `(def s (+ s i))` in the body of a loop is now an error, because it refers to the new `s`. Use
  `(set! s (+ s i))`.
- In `letrec`, it is an error to use a variable before its initialization, instead of getting `missing`.
- `if` and `set!` with too many arguments are errors, instead of ignoring some of them.
- The lists in the arguments of a macro have their location in the file, so they are no longer of type `Cons`. Use
  `pair?`, or the type `List`, instead of `(isa x Cons)`.

Library:

- The elements of vectors keep their types, so `(vector 1 2.5)` has an integer and a float. For linear algebra, use
  `(vect 1 2.5)`. A vector literal inside another one is an element, instead of being flattened.
- `vector-copy!` copies all the elements, and it is an error if they do not fit, instead of copying only some of them.
- `integer?`, `rational?`, `real?`, `complex?`, `exact?` and `exact-integer?` are false for booleans. `rational?` is
  true for finite floats.
- Pairs are shown as in other Lisps, e.g., `(1 2 . 3)`, with quotes in their strings.
- Calling a parameter with an argument, as in `(p v)`, changes its value for all tasks that share it, and applies the
  converter. The values given by `parameterize` are also seen by the tasks that are started inside it.

Object system:

- With multiple inheritance, the order of the superclasses is the one of CLOS and Python, so another method might be
  called. It is an error if the superclasses have contradictory orders.
- `defgeneric` keeps the methods that the generic function already has, and `defclass` keeps a class that has the same
  superclasses and slots.
- Julia types as specializers, method combinations other than `standard`, and unknown slot options in `@defclass` are
  errors.

### New features

- Hygienic macros, with `define-syntax`, `let-syntax`, `letrec-syntax`, `syntax-rules` and `syntax-error`, as in R7RS.
- The macros of JiL work in any module, including in precompiled packages, and not only in `Main`. `(using ...)` also
  loads packages.
- Syntax errors show the file and the line. The REPL asks for more input in all unfinished forms and comments.
- Stack traces have the locations of the JiL code and, in the REPL, show its calls as JiL forms.
- `jilLocal"..."` evaluates JiL forms inside Julia code, using the local variables around them.
- A string before the body documents a function, variable, macro or type, and all exported names are documented.
- `struct`, `mutable-struct` and `type` accept a supertype. Fields and variables can have types, as in `(:: x Int)`.
- `set!` can assign fields, as in `(set! (. p x) 1)`, and the global variables that the module defines in Julia.
- Square brackets can be used instead of parentheses inside JiL forms, as in `(let ([x 1]) x)`.
- `#;` comments, all named characters of R7RS, hexadecimal digits, as in `#xff`, the exponents `d`, `f`, `l` and `s`,
  and integers that do not fit in an `Int`.
- Methods of the object system can have the roles `:before` and `:after`, optional parameters and rest parameters, and
  can accept different numbers of arguments.
- Error objects, with `error-object?`, `error-object-message` and `error-object-irritants`.
- `write` uses a syntax that JiL can read again. `number?` and `vector-fill!` are exported.
- `=`, `<`, `>`, `>=`, `string=?` and `string-ci=?` accept more than two arguments, as `<=` already did.
- `string->number` accepts all numbers of JiL, and returns `false` for other strings. `number->string` and `exact`
  also accept numbers that are not integers.
- JiL also loads on the development version of Julia, and its forms can be evaluated from C with `jl_eval_string`.

### Performance

- `do`, and a named let that calls itself in tail position, are loops, so they do not use the stack.
- The operations on lists do not use the stack, so they accept very long lists.
- Calling a generic function takes less than a microsecond, instead of about 30.
- Using a new function name in a JiL form no longer takes several additional milliseconds of compilation.

### Fixed

- Julia code with a line that starts with an open parenthesis inside a statement can be read when JiL is loaded.
- Files with LF line endings or with non-ASCII text are read correctly.
- `set!` can assign a variable that is defined in an enclosing body. Before, it was an error, or it changed a global
  variable with the same name.
- `lambda` and `for` evaluate all the forms in their body, instead of only the first one.
- Each iteration of `do` has its own variables, so the functions created in its body keep their values.
- `guard` raises again the exceptions that no clause handles.
- Parameters with the same initial value are independent, and `parameterize` applies the converter.
- In the clauses `(test)` and `(test => f)` of `cond`, `0` is true.
- `equal?` and the hash of lists do not depend on how the data was created, so lists are always found when they are
  the keys of a dictionary.
- The code generated for quasiquote and for the macros of JiL does not depend on the names of local variables, e.g.,
  `cons` or `loop`.
- In the object system, slots declared again in a subclass are not duplicated, more specific methods are always called
  first, and a method can have a parameter without a class before one with a class.

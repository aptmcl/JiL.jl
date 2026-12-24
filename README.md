# JiL

[![Stable](https://img.shields.io/badge/docs-stable-blue.svg)](https://aptmcl.github.io/JiL.jl/stable/)
[![Dev](https://img.shields.io/badge/docs-dev-blue.svg)](https://aptmcl.github.io/JiL.jl/dev/)
[![Build Status](https://github.com/aptmcl/JiL.jl/actions/workflows/CI.yml/badge.svg?branch=master)](https://github.com/aptmcl/JiL.jl/actions/workflows/CI.yml?query=branch%3Amaster)
[![Coverage](https://codecov.io/gh/aptmcl/JiL.jl/branch/master/graph/badge.svg)](https://codecov.io/gh/aptmcl/JiL.jl)

JiL means _JiL is Lisp_.

Jil is a Lisp syntax for Julia.

On the most basic level, JiL is about supporting a fully-parenthesized prefix syntax for Julia.

However, JiL is much more than just that. In the good tradition of Lisp, we plan to develop JiL on top of JiL, improving the syntax and supporting different programming approaches.

## Installation

JiL needs Julia 1.12 or later.

Install with the Julia package manager [Pkg](https://pkgdocs.julialang.org/):

```jl
pkg> add JiL  # Press ']' to enter the Pkg REPL mode.
```
or
```jl
julia> using Pkg; Pkg.add("JiL")
```

## Usage

```jl
using JiL
```

You can use Julia syntax

```jl
julia> 1 + 2 + 3
6

julia> 1 + 2*3^4
163
```
But you can also use Lisp syntax

```scheme
julia> (+ 1 2 3)
6

julia> (+ 1 (* 2 (^ 3 4)))
163

```
You can define functions using Julia syntax

```scheme
julia> foo(x, y, z) = x + y + z
foo (generic function with 1 method)
```
But you can also define functions using Lisp syntax

```scheme
julia> (def (foo x y z) (+ x y z))
foo (generic function with 1 method)
```
You can call it using Julia syntax
```scheme
julia> foo(1, 2, 3)
6
```
But you can also call it using Lisp syntax
```scheme
julia> (foo 1 2 3)
6
```
Function definition leverage all Julia capabilities, albeit at a very lower level.
The goal is that higher level syntaxes can be defined on top of these capabilities.

Optional parameters
```scheme
julia> (def (bar x (kw y 1)) (list x y))
bar (generic function with 2 methods)

julia> (bar 2 3)
(2 3)

julia> (bar 2)
(2 1)
```
Vargars
```scheme
julia> (def (mytuple (... args)) args)
mytuple (generic function with 1 method)
```
Note: the arguments are collected in a tuple
```scheme
julia> (mytuple 1 2 3)
(1, 2, 3)
```
Mandatory and varargs
```scheme
julia> (def (baz x (... others)) (tuple x others))
baz (generic function with 1 method)

julia> (baz 1 2 3 4)
(1, (2, 3, 4))
```
Splatting
```scheme
julia> (def (quux x (... args)) (tuple x (... args)))
quux (generic function with 1 method)

julia> (quux 1 2 3 4)
(1, 2, 3, 4)
```
Keyword parameters must come before mandatory
```scheme
julia> (def (foobar (parameters (kw y 2) z (... others)) x) (tuple x y z others))
foobar (generic function with 1 method)
```
The same applies to calls with keyword arguments
```scheme
julia> (foobar (kw z 3) (kw a 1) (kw b 2) 1)
(1, 2, 3, Base.Pairs(:a => 1, :b => 2))
```
Being a Lisp, lists are available
```scheme
julia> (def a-list (list 1 2 3))
(1 2 3)

julia> (car a-list)
1

julia> (cadr a-list)
2

julia> (null? a-list)
false

julia> (null? (cdddr a-list))
true
```
Non-traditionalists might prefer modern equivalents to car, cdr, and null?, e.g.,
head, tail, empty?
```scheme
julia> (def (append l1 l2)
         (if (empty? l1)
           l2
           (cons (head l1)
                 (append (tail l1) l2))))
append (generic function with 1 method)

julia> (append (list 1 2 3) (list 4 5 6))
(1 2 3 4 5 6)
```
BTW, Julia macros are available
```scheme
julia> (@time (append (list 1 2 3) (list 4 5 6)))
  0.000008 seconds (12 allocations: 384 bytes)
(1 2 3 4 5 6)
```
Being a Lisp, pairs are also available
```scheme
julia> (def a-pair (cons 1 2))
(1 . 2)

julia> (car a-pair)
1

julia> (cdr a-pair)
2
```
Differently from traditional Lisps, lists are not made of pairs.
```scheme
julia> (cons 1 (cons 2 (cons 3 nil)))
(1 2 3)

julia> (cons 1 (cons 2 3))
(1 2 . 3)
```
However, list can symbolically represent non-proper lists through the use of the splat symbol ...
```scheme
julia> (as-list (cons 1 (cons 2 (cons 3 (list)))))
(1 2 3)

julia> (as-list (cons 1 (cons 2 3)))
(1 2 (... 3))
```
BTW, tuples can also be converted to lists
```scheme
julia> (as-list (tuple 1 2 3))
(1 2 3)
```
We can also define macros.
Note that these are not Julia macros, they are JiL macros. 
As an example, consider the form (when <condition> <action>)
```scheme
julia> (macro when (condition action)
         (list (quote if) condition action (quote nothing)))
@when##241 (macro with 1 method)
```
Let's test it
```scheme
julia> (when (= (+ 1 1) 3)
         (println "Good math"))

julia> (when (= (+ 1 1) 2)
         (println "Good math"))
Good math
```
Let's define a more sophisticated macro: cond
cond takes an arbitrary number of clauses, so we need varargs.
Here, it is important to remember that varargs are tuples.
If we prefer to process them as lists, we need to convert them first.
```scheme
julia> (macro cond ((... clauses))
          (let ((clauses (as-list clauses)))
            (if (null? clauses)
              'false
              (list 'if (if (eq? (caar clauses) 'else) 'true (caar clauses))
                    (cons 'begin (cdar clauses))
                          (cons 'cond (cdr clauses))))))
```
Here is an example:
```scheme
julia> (def (sign x)
         (cond ((> x 0) +1)
               ((< x 0) -1)
               (else 0)))
sign (generic function with 1 method)

julia> (sign (sin (/ pi 2)))
1

julia> (sign (sin (* 3 (/ pi 2))))
-1

julia> (sign (sin pi))
0
```
BTW, Julia types can be referenced
```scheme
julia> (def (explain arg)
         (cond ((isa arg String) "a string")
               ((isa arg Int) "an integer")
               (else "something else")))
explain (generic function with 1 method)

julia> (explain "Hi")
"a string"

julia> (explain 123)
"an integer"

julia> (explain 1.23)
"something else"
```
Macro entusiasts might like to know that quasiquotation
is available through the traditional characters ` and , and ,@.
This simplifies the generalization of the when macro to 
accept any number of actions.
```scheme
julia> (macro when (condition (... actions))
         (let ((actions (as-list actions)))
           `(if ,condition 
              (begin ,@actions)
              nothing)))

julia> (when (= (+ 1 1) 3)
         (println "Good math")
         (println "You deserve a prize"))

julia> (when (= (+ 1 1) 2)
         (println "Good math")
         (println "You deserve a prize"))
Good math
You deserve a prize
```
Just like any other Lisp, JiL allows manual macroexpanding for
debugging purposes
```scheme
julia> (macroexpand (when (= (+ 1 1) 3)
                      (println "Good math")
                      (println "You deserve a prize")))
(if (= (+ 1 1) 3)
  (begin
    (println "Good math")
    (println "You deserve a prize"))
  nothing)
```
Scheme tradionalists might prefer to specify varargs 
using the dot notation. Clearly, we can convert from dot notation
to varargs using the as-list function but, as before, the actual 
varargs will be collected in a tuple which we will have to convert
into a list. We can abstract that process with a macro-defining 
macro for Scheme's define.
We start by defining two functions, one to maybe wrap multiple
forms in a begin expression.
```scheme
(def (maybe-wrap-in-begin form extra-forms)
  (if (isempty extra-forms)
    form
    `(begin ,form ,@extra-forms)))
```
Next, we define a function to possibly convert the last vararg
parameter into a list and wrap the body with a new scope for
the converted parameter.
```scheme

(def (maybe-convert-last-to-list params body)
  (if (null? params)
    body
    (let ((param (last params)))
      (if (and (pair? param) (eq? (car param) '...))
        (let ((param-name (cadr param)))
          `(let ((,param-name (as-list ,param-name)))
             ,body))
           body))))
```
Now, we can define the define macro.
```scheme

(def define 
  (macro (sig form (... extra-forms))
    (let ((body (maybe-wrap-in-begin form (as-list extra-forms))))
      (if (symbol? sig)
        `(def ,sig ,body)
        (let ((name (car sig))
              (params (as-list (cdr sig))))
          `(def (,name ,@params)
             ,(maybe-convert-last-to-list params body)))))))
```
Here are a few examples of use.
```scheme
julia> (define answer 42)
42

julia> (define (mystery a b) (list a b))
mystery (generic function with 1 method)

julia> (define (mystery a . b) (list a b))
mystery (generic function with 2 methods)

julia> (mystery 1 2)
(1 2)

julia> (mystery 1 2 3)
(1 (2 3))

julia> (mystery 1)
(1 ())
```
We can apply the same principles to provide a simplified 
form of macro definition
```scheme
(def defmacro 
  (macro (sig form (... extra-forms))
    (let ((name (car sig))
          (params (as-list (cdr sig)))
          (body (maybe-wrap-in-begin form (as-list extra-forms))))
      `(def ,name 
         (macro ,params
           ,(maybe-convert-last-to-list params body))))))
```
Using this form we can further simplify the definition of
the when macro.

```scheme
(defmacro (when condition . actions)
  `(if ,condition 
     (begin ,@actions)
     nothing))
```

Note that macro bindings use lexical scope. This means that the traditional lexical shadowing rules apply.
Note that it does not mean that the macro body captures the local scope. It doesn't. 
This does not prevent the macro from expanding into names that are bound in the local scope.

Here is a contrived example that demonstrates shadowing:

```scheme
julia> (macro foo () '"Outer macro")
@foo##242 (macro with 1 method)

julia> (list (foo) 
         (let ((foo (lambda () "Inner function")))
           (list (foo)
             (let ()
               (macro foo () '"Inner macro")
               (foo)))))
("Outer macro" ("Inner function" "Inner macro"))
```

The pattern 
```scheme
(let ()
  (macro ...)
  ...)
```
illustrates the creation of locally-scoped macros. This pattern is directly supported
by the macrolet form:

```scheme
(list (foo) 
  (let ((foo (lambda () "Inner function")))
    (list (foo)
      (macrolet ((foo () '"Inner macro"))
        (foo)))))
```

Obviously, these macros suffer from a total lack of hygiene and _intended_ name capture is an obvious possibility.

```scheme
julia> (defmacro (capture-i)
         'i)
@capture-i##252 (macro with 1 method)

julia> (let ((i 10))
         (+ (capture-i)
            (let ((i 20))
              (capture-i))))
30
```

Obviously, these macros suffer from a total lack of hygiene and _unintended_ name capture is an obvious possibility.

```scheme
julia> (defmacro (captured-i expr)
         `(let ((i 10))
            ,expr))
@captured-i##253 (macro with 1 method)

julia> (let ((i 20))
         (+ i (captured-i i)))
30
```

Obviously, when needed, gensym should be used:

```scheme
julia> (defmacro (non-captured-i expr)
         (let ((i (gensym)))
           `(let ((,i 10))
              ,expr)))
@non-captured-i##254 (macro with 1 method)

julia> (let ((i 20))
         (+ i (non-captured-i i)))
40
```

Identifier macros are also available, via symbol-macro and symbol-macrolet. Here are two examples:

```scheme
julia> (symbol-macro rnd (rand Int8))
@rnd##249 (macro with 1 method)

julia> (list rnd rnd rnd)
(55 30 -89)

julia> (symbol-macrolet ((x 'foo))
         (list x (let ((x 'bar)) x)))
(foo bar)
```

The special forms, e.g., `if`, `for` or `type`, are always recognized, so it is an error to define
a function, macro or struct with one of these names. Variables can have these names. There are
two exceptions:

- `=`, `values`, `vect` and `tuple` look like functions. When there is a local variable, macro or
  a definition in the module with that name, a call uses it instead.
- `type`, `struct`, `mutable-struct`, `module`, `using` and `export` only make sense at toplevel.
  In a local scope, they can be the names of functions.

## Mixing Julia and JiL

In a file or in the REPL, an open parenthesis at the beginning of a line starts a JiL form,
and so does one that is preceded by a quote or a backquote. Everything else is Julia. To
write Julia code that starts with a parenthesis, precede it with a space. As `'('` is a
Julia character, a quoted list that starts with another quote needs a space between them,
as in `'( 'a b)`. Files whose first
line is `#lang:jil` only have JiL forms. That line cannot have anything else, except spaces.

The JiL comments can also be used between forms, either at the beginning of a line or after
a JiL form:

```scheme
; This is a comment
(def x 1) ; and so is this
#| These can have
   several lines |#
```

This means that a semicolon after a JiL form does not separate it from other code in the
same line. When there is no `|#`, `#|` starts a Julia comment, so that lines such as
`#| echo: false` keep their meaning.

JiL forms can also be inside Julia code, in the string macro `jilLocal`. They can use and
assign the local variables of the Julia code, while their definitions are only visible inside
the string:

```jl
julia> function scale(v, n)
         jilLocal"(map (lambda (x) (* n x)) v)"
       end
scale (generic function with 1 method)

julia> scale([1, 2], 3)
2-element Vector{Int64}:
 3
 6
```

As in Julia, a function that assigns a global variable needs to declare it, as in
`jilLocal"(global x) (set! x 1)"`. A local variable of Julia with the name of a JiL macro or
special form, e.g., `when`, can be used in the string, but not called. On the other hand, the string macro `jilEval` evaluates
the forms at the toplevel of the module, even when it is inside, e.g., a `let`. Thus, its
definitions are global, it does not use local variables, and it cannot be used inside a function.

## Literals

Numbers have the same types as in Julia, including the ones that do not fit in an `Int`.
Besides the Julia syntax for decimal numbers, there are fractions and prefixes for the radix
(`#b`, `#o`, `#d` and `#x`) and the exactness (`#e` and `#i`):

```scheme
julia> (list 1.5f0 99999999999999999999 1/3 #xff #x-1/a #e1.5 #i1/2)
(1.5f0 99999999999999999999 1//3 255 -1//10 3//2 0.5)
```

| Syntax | Meaning |
|---|---|
| `#t`, `#true`, `true` | True |
| `#f`, `#false`, `false` | False |
| `#\a`, `#\(`, `#\space`, `#\x3bb` | Characters. The names are the ones of R7RS, plus `linefeed`, `nul`, `page` and `rubout` |
| `"a\tb"` | A string, with the escape sequences of Julia. Contrary to R7RS, there is no semicolon after `\x41` |
| `#(1 2 3)` | A vector. It is a constant, so use `(vector 1 2 3)` for vectors that are going to be modified |
| `#:name` | A keyword |
| `#{a b}#` | A symbol with any characters |
| `#;form` | Ignores the form |
| `#0=form`, `#0#` | A form that is used again in the same toplevel form |

A backslash at the end of a line of a string joins it to the next one.

## Library

JiL includes many functions of R7RS. These are the ones that need some explanation:

- The comparisons `=`, `<`, `>`, `<=`, `>=`, `string=?` and `string-ci=?` accept any number of arguments, including
  in `(apply < l)`. As in Julia, `(< 3)` is the function that compares its argument with 3, and `<` as a value, e.g.,
  `(sort v (kw lt <))`, is the function from Julia, which only accepts two arguments.
- The elements of a vector keep their types, so `(vector 1 2.5)` contains an integer and a float, while
  Julia's `[1, 2.5]` contains two floats. For numerical code, e.g., products with matrices, use elements of a single
  type, as in `(vector 1.0 2.5)`, or `(vect 1 2.5)`, which is the same as in Julia.
- `exact` converts a float to the integer or the fraction with the same value.
- `floor`, `ceiling`, `truncate` and `round` compute an integer, contrary to R7RS. For the usual floats, it is an `Int`,
  and it is an error if the result does not fit. For these, use, e.g., `(exact x)` or `(floor (big x))`.
- `string->number` accepts the same syntax as JiL code and returns `false` for all other strings.
- `write` uses the syntax of JiL code, so that the output can be read again, and `display` shows only the text of
  strings, characters and symbols:

```scheme
julia> (write (list "a b" #\c 'd 1/2 (vector 1 "e")))
("a b" #\c d 1/2 #(1 "e"))

julia> (display (list "a b" #\c 'd))
(a b c d)
```

A parameter has a value that changes during the evaluation of the body of `parameterize`, including the tasks that
are started there. The optional second argument of `make-parameter` converts all values given to the parameter:

```scheme
julia> (define radix (make-parameter 10 (lambda (x) (if (<= 2 x 16) x (error "invalid radix")))))
Parameter(10)

julia> (define (show-number n) (number->string n (radix)))
show-number (generic function with 1 method)

julia> (list (show-number 12) (parameterize ((radix 2)) (show-number 12)))
("12" "1100")
```

`(radix 16)` changes the current value.

## Types and structs

`(:: x Int)` is the variable `x` with a type. It can be used wherever a variable is defined, e.g., in
parameters, `define`, `let`, `for`, `do` and `define-values`, and in the fields of structs. In parameters,
the type selects the method that is called. In all others, the values are converted to the type.
Elsewhere, `(:: x Int)` checks that the value of `x` has that type.

`type` defines an abstract type, and `struct` and `mutable-struct` define types with fields. To
define a subtype, replace the name with a list containing the name and the supertype:

```scheme
julia> (type Shape)

julia> (type (Round Shape))

julia> (mutable-struct (Circle Round) (:: radius Float64) name)

julia> (define (area (:: c Circle)) (* 3 (square (. c radius))))
area (generic function with 1 method)

julia> (define c (Circle 1 "unit"))
Circle(1.0, "unit")

julia> (area c)
3.0
```

`(. c radius)` is a field of an object. It can also be assigned, alone or together with variables:

```scheme
julia> (set! (. c radius) 2)
2

julia> (define old-name "")
""

julia> (set! (old-name (. c name)) (values (. c name) "double"))
("unit", "double")

julia> c
Circle(2.0, "double")
```

## Internal definitions

A definition inside the body of a function, `let`, `for`, etc, creates a variable (or
function, or macro) that only exists in that body, even when there is another with the
same name outside. To change an existing variable, use `set!`:

```scheme
julia> (def total 100)
100

julia> (define (sum-all numbers)
         (define total 0)
         (for (n numbers)
           (set! total (+ total n)))
         total)
sum-all (generic function with 1 method)

julia> (list (sum-all '(1 2 3)) total)
(6 100)
```

With `set!`, the variable must already exist, either as a local variable or as a global
variable of the module, defined in JiL or in Julia.

## Loops and recursion

Contrary to Scheme, Julia does not optimize tail calls, so a function that calls itself
too many times overflows the stack, even when the call is the last thing that it does.
For long iterations, use `do` or a named `let`, which are compiled to Julia loops:

```scheme
julia> (let loop ((i 0) (sum 0))
         (if (= i 1000000)
             sum
             (loop (+ i 1) (+ sum i))))
499999500000

julia> (do ((i 0 (+ i 1))
            (sum 0 (+ sum i)))
           ((= i 1000000) sum))
499999500000
```

In a named `let`, this only applies to the calls that are in tail position. All others
are normal function calls. Each iteration has its own variables, so closures that capture
them are not affected by the following iterations.

## Modules and packages

JiL code can be used in any module or package. The macros defined in JiL (e.g.,
`define`, `cond`, `when`) are available in all JiL forms, provided that the module
includes `using JiL`. They are not exported as Julia names, so they do not conflict
with other packages: after `using JiL, LinearAlgebra`, `(cond ...)` is JiL's macro,
while `cond(A)` is the function from LinearAlgebra.

A module can also define macros for others to use. They need to be exported, like
any other name, and it does not matter whether they are then imported in JiL or in
Julia.

```scheme
julia> (module Incs
         (export inc)
         (macro inc (x) `(+ ,x 1)))
Main.Incs

julia> (using .Incs)

julia> (inc 5)
6
```

A few names have different meanings in JiL and in Julia: `floor`, `round`, `truncate`,
`rationalize`, `display`, `write`, and `values`. In Julia code, they are the ones from Julia and, in
JiL forms, they are the ones from JiL:

```scheme
julia> round(2.7)
3.0

julia> (round 2.7)
3
```

If the module has its own definition for one of these names, or imports a different one,
then that is the one used in both languages. Importing Julia's own version (e.g., with
`using Base: round`) does not change the meaning in JiL forms, but `(def round (. Base round))`
does. To extend JiL's `display` and `write` with methods for other types, use, e.g.,
`(module-def JiL (display (:: p Point)) ...)`.

## Object system

JiL has an object system similar to the one of Common Lisp (CLOS), which is independent from Julia's
types. A class has superclasses and slots, and a generic function has methods that are specialized on
the classes of its arguments:

```scheme
julia> (defclass Shape () ((name :initform "shape" :reader shape-name)))
<Class Shape>

julia> (defclass Circle (Shape) (center (radius :initform 1) (name :initform "circle")))
<Class Circle>

julia> (defmethod describe-shape ((s Shape)) (list (shape-name s)))
<MultiMethod describe-shape(Shape)>

julia> (defmethod describe-shape ((c Circle)) (append (call_next_method) (list (. c radius))))
<MultiMethod describe-shape(Circle)>

julia> (describe-shape (new Circle (kw radius 5)))
("circle" 5)
```

A slot is a name or a list with the name and its options: `:initform`, with an expression that is
evaluated for each new instance, `:reader`, and `:writer`, with the names of the functions that read
and change the slot. A slot that is declared again in a subclass is the same slot, and it keeps its
initial value unless the subclass provides another one. A slot without an initial value is `missing`.

In a method, the parameters without a class accept any value, including the ones that are not instances.
Julia types cannot be used as classes. As in functions, the last parameters might be optional or a rest
parameter, but not keywords. Methods with different numbers of parameters can coexist. When a call has
several applicable methods, the most specific one is called, and `(call_next_method)` calls the next
one with the same arguments.

A method might have a role after the name of the function. The `:before` and `:after` methods run
before and after the others, and their values are ignored:

```scheme
julia> (defmethod describe-shape :before ((s Shape)) (println "Describing..."))
<MultiMethod describe-shape(Shape)>

julia> (describe-shape (new Shape))
Describing...
("shape")
```

To change how instances are printed, add methods to `print_object`, e.g.,
`(defmethod print_object ((s Shape) io) (print io "a shape"))`, and to change how they are
initialized, to `initialize`.

It is possible to evaluate the definitions again. `defgeneric` preserves the methods of a generic function
that the module already has, and `defclass` preserves a class when its superclasses and slots are the same.
Otherwise, it creates another class, with a warning, because the previous methods, subclasses and
instances still refer to the previous one. When only the initial values change, the subclasses
need to be evaluated again to inherit them.

In Julia, the same definitions are written as follows:

```julia
@defclass(Shape, [], [[name="shape", reader=shape_name]])
@defclass(Circle, [Shape], [center, radius=1, name="circle"])
@defmethod describe_shape(s::Shape) = [shape_name(s)]
@defmethod before describe_shape(s::Shape) = println("Describing...")
```

A package can add methods to the generic functions of other packages. They are added again after
the package is loaded. If the package needs them in its `__init__` function, it should start with
`JiL.register_methods(@__MODULE__)`. Classes, generic functions and instances cannot be serialized
nor sent to other processes.

## Source locations and error reporting

JiL records source locations from the reader all the way into the compiled
code, so the standard Julia tooling sees the `.jil` sources: `functionloc`,
`@edit`, the profiler, and the debugger point at the `(def ...)` form, and
stack traces are attributed to the statement (and even the `if` branch)
that failed. Forms spliced by a macro keep their own location through the
expansion, so an error inside a `(when ...)` body points at the line the
user actually wrote; forms freshly built by a macro are attributed to the
macro call site.

In interactive sessions, JiL also takes over the presentation of stack
traces:

- Frames of JiL functions render their signatures as s-expressions,
  e.g. `(apply-twice (:: f risky/lambda:7) (:: x Int64))`.
- Anonymous functions are named after their context: a `lambda` at line 7
  of `(def (risky y) ...)` appears as `risky/lambda:7` instead of
  Julia's `(::var"#12#13")`.
- Frames belonging to JiL's own machinery are hidden, so `(car (list))`
  reports `head applied to an empty list` directly above the caller's
  frame. If hiding them would remove every frame, the full trace is shown.

This is installed automatically when JiL is loaded interactively
(`install_jil_backtraces`) and `restore_julia_backtraces` undoes it.
Programmatic `stacktrace()` results and non-interactive error printing are
unaffected.

A `MethodError` involving JiL functions or JiL data is additionally
restated in JiL syntax:

```
julia> (+ (list 1 2) 3)
ERROR: MethodError: no method matching +(::Cons{Int64}, ::Int64)
The function `+` exists, but no method is defined for this combination of argument types.
In JiL syntax, the failed call was (+ (1 2) 3).
...
```

Finally, JiL provides error objects in the R7RS mold. A `JiLError`
carries a message and a list of irritants, and the accessors also accept
Julia exceptions, so `guard` clauses can inspect whatever was raised:

```scheme
julia> (guard (e ((error-object? e)
                  (list (error-object-message e)
                        (error-object-irritants e))))
         (raise (JiLError "no such color" (list 'red))))
("no such color" (red))
```



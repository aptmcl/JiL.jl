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

JiL is not a registered package, so install it from its repository with the Julia package manager
[Pkg](https://pkgdocs.julialang.org/):

```jl
julia> using Pkg; Pkg.add(url="https://github.com/aptmcl/JiL.jl")
```

This installs the latest development version. For a specific release, add its tag, e.g., `rev="v0.2.0"`, after the `url`.
The changes in each release are in [NEWS.md](NEWS.md).

## Usage

```jl
using JiL
```

From then on, an open parenthesis at the beginning of a line starts a JiL form, both in the REPL and
in the files that are loaded (see [Files and scripts](#files-and-scripts)).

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
debugging purposes. The result is the Julia code of the expansion
```scheme
julia> (macroexpand (when (= (+ 1 1) 3)
                      (println "Good math")
                      (println "You deserve a prize")))
:(if 1 + 1 == 3
      println("Good math")
      println("You deserve a prize")
  else
      nothing
  end)
```
Scheme tradionalists might prefer to specify varargs 
using the dot notation. Clearly, we can convert from dot notation
to varargs using the as-list function but, as before, the actual 
varargs will be collected in a tuple which we will have to convert
into a list. We can abstract that process with a macro-defining 
macro for Scheme's define. JiL already includes this macro, as well as all others in this section.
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
(macro define (sig form (... extra-forms))
  (let ((body (maybe-wrap-in-begin form (as-list extra-forms))))
    (if (symbol? sig)
      `(def ,sig ,body)
      (let ((name (car sig))
            (params (as-list (cdr sig))))
        `(def (,name ,@params)
           ,(maybe-convert-last-to-list params body))))))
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
(macro defmacro (sig form (... extra-forms))
  (let ((name (car sig))
        (params (as-list (cdr sig)))
        (body (maybe-wrap-in-begin form (as-list extra-forms))))
    `(macro ,name ,params
       ,(maybe-convert-last-to-list params body))))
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
julia> (macro where-am-i () '"Outer macro")

julia> (list (where-am-i)
         (let ((where-am-i (lambda () "Inner function")))
           (list (where-am-i)
             (let ()
               (macro where-am-i () '"Inner macro")
               (where-am-i)))))
("Outer macro" ("Inner function" "Inner macro"))
```

The pattern 
```text
(let ()
  (macro ...)
  ...)
```
illustrates the creation of locally-scoped macros. This pattern is directly supported
by the macrolet form:

```scheme
julia> (list (where-am-i)
         (let ((where-am-i (lambda () "Inner function")))
           (list (where-am-i)
             (macrolet ((where-am-i () '"Inner macro"))
               (where-am-i)))))
("Outer macro" ("Inner function" "Inner macro"))
```

Obviously, these macros suffer from a total lack of hygiene and _intended_ name capture is an obvious possibility.

```scheme
julia> (defmacro (capture-i)
         'i)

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

julia> (let ((i 20))
         (+ i (non-captured-i i)))
40
```

Identifier macros are also available, via symbol-macro and symbol-macrolet. Here are two examples:

```scheme
julia> (def ticks 0)
0

julia> (symbol-macro tick (set! ticks (+ ticks 1)))

julia> (list tick tick tick)
(1 2 3)

julia> (symbol-macrolet ((x 'foo))
         (list x (let ((x 'bar)) x)))
(foo bar)
```

### Hygienic macros

The macros defined by `define-syntax` and `syntax-rules`, as in R7RS, are hygienic. Each rule has a pattern and
a template, and the macro call is replaced by the template of the first pattern that matches it:

```scheme
julia> (define-syntax swap!
         (syntax-rules ()
           ((_ a b) (let ((temp a)) (set! a b) (set! b temp)))))

julia> (let ((temp 1) (other 2))
         (swap! temp other)
         (list temp other))
(2 1)
```

The variable `temp` of the macro is not the one of the user, so there is no need for `gensym`. Moreover, all other
names in the template have the meaning that they have where the macro is defined, even when the macro is used in
another module or where there are local variables with the same names:

```scheme
julia> (define rate 2)
2

julia> (define-syntax converted
         (syntax-rules ()
           ((_ x) (* rate x))))

julia> (let ((rate 10) (* +))
         (converted rate))
20
```

In a pattern, `_` matches any form and `...` means that the form before it might occur any number of times. In the
template, `...` repeats the form before it:

```scheme
julia> (define-syntax my-let*
         (syntax-rules ()
           ((_ () body ...) (let () body ...))
           ((_ ((name init) more ...) body ...)
            (let ((name init))
              (my-let* (more ...) body ...)))))

julia> (my-let* ((a 1) (b (+ a 1)) (c (* b 2)))
         (list a b c))
(1 2 4)
```

The names in the list after `syntax-rules` are literals, which only match the same name:

```scheme
julia> (define-syntax for-each-in
         (syntax-rules (in)
           ((_ x in seq body ...) (for (x seq) body ...))))

julia> (let ((sum 0))
         (for-each-in x in '(1 2 3)
           (set! sum (+ sum x)))
         sum)
6
```

These are the other features:

- Patterns can also have dots, as in `(_ first . rest)`, vectors, as in `(_ #(x ...))`, and forms after the
  ellipsis, as in `(_ x ... last)`. The ellipses can be nested.
- `(... ...)` is an ellipsis in the expansion, for macros that define macros. Another name can be used
  as the ellipsis, as in `(syntax-rules ::: () ((_ x :::) (list x :::)))`.
- `(let-syntax ((name (syntax-rules ...)) ...) body ...)` defines local macros. With `letrec-syntax`, they can use
  each other. A `define-syntax` in a body also defines a local macro.
- `(syntax-error "message" form ...)`, as a template, reports a wrong use of the macro.
- A macro can use itself, but it is an error to have more than 1000 macro calls inside each other.

There are some exceptions to hygiene:

- When a macro is used at toplevel, the global definitions in its template have the names that are written there.
- The names of fields and of keyword parameters are always the ones that are written. It is an error to use a local
  macro where a keyword parameter hides a variable that it needs.
- The special forms, e.g., `if`, always have their usual meaning when they are used as operators. The names `else`, `=>`,
  `_`, `kw`, `parameters`, `quasiquote`, `unquote`, `unquote-splicing`, `syntax-rules`, `call_next_method` and the ones
  that start with a colon, e.g., `:initform`, are recognized as they are written, so a template should not use them as
  variables.
- In a template, the macros defined by `macro`, `defmacro` or `macrolet` get other names in place of the ones that the
  template inserts, so they can put them in the code but not compare them with other names. Conversely, when these
  macros are defined in a template, their code cannot refer to the variables of that template.
- The names that these macros insert, including the macros of JiL, e.g., `case`, `delay` and `guard`, have the meaning
  that they have where the template is used. Thus, a local variable `eqv?` changes a `case` that is in a template.
- The names inside `(julia "...")` have the meaning that they have where the template is used, so they never refer to
  the variables of the template nor to the ones of the module of the macro.
- A local variable that hides another one that is needed by a visible local macro has another name in Julia, which is
  seen by the macros of Julia, e.g., `@show`.

### Names of special forms

The special forms, e.g., `if`, `for` or `type`, are always recognized, so it is an error to define
a function, macro or struct with one of these names. Variables can have these names. There are
two exceptions:

- `=`, `values`, `vect` and `tuple` look like functions. When there is a local variable, macro or
  a definition in the module with that name, a call uses it instead.
- `type`, `struct`, `mutable-struct`, `module`, `using` and `export` only make sense at toplevel.
  In a local scope, they can be the names of functions.

## Documentation

A string before the body documents a function, a variable, a macro, or a type, in the forms `def`, `defconst`,
`define`, `macro`, `defmacro`, `define-syntax`, `symbol-macro`, `struct`, `mutable-struct` and `type`. As in Julia, the
documentation is shown by the help mode of the REPL and by `@doc`:

```scheme
julia> (def (fahrenheit celsius)
         "Convert a temperature from Celsius to Fahrenheit."
         (+ (/ (* celsius 9) 5) 32))
fahrenheit (generic function with 1 method)

julia> (@doc fahrenheit)
  Convert a temperature from Celsius to Fahrenheit.

julia> (def absolute-zero "The lowest temperature, in Celsius." -273.15)
-273.15

julia> (struct Reading "A temperature and its place." celsius place)
```

What is defined by other forms, e.g., `defclass` and `defgeneric`, can be documented afterwards, as in
`(@doc "A geometric shape." Shape)`.

A string that is the only form of the body is the value, and not the documentation, except in types.
Only the definitions of a module can be documented. In internal definitions, the string is ignored.

All names that JiL exports are documented, e.g., `(@doc car)`. The macros of JiL are not exported,
so use `(@doc (. JiL cond))` or, in the help mode, `JiL.cond`. The help mode uses the syntax of Julia, so
other names need `var"..."`, as in `var"absolute-zero"` or `JiL.var"delay-force"`.

## Files and scripts

JiL code can be in two kinds of files:

- The ones whose first line is `#lang:jil` only have JiL forms. The usual extension is `.jil`.
- All others might have both Julia code and JiL forms, as in the REPL
  (see [Mixing Julia and JiL](#mixing-julia-and-jil)).

For example, this might be the content of the file `hello.jil`:

```text
#lang:jil

(define (hello name)
  (println "Hello, " name "!"))

(hello "world")
```

To load a file, use `include("hello.jil")` or, in JiL, `(include "hello.jil")`, after `using JiL`.

Julia parses an entire file before evaluating it. Thus, JiL needs to be loaded _before_ the file that uses
it, and a script that starts with `using JiL` cannot have JiL forms in the same file. To run a script, use

```text
julia -e "using JiL; include(ARGS[1])" hello.jil
```

Likewise, the main file of a package, e.g., `src/MyPackage.jl`, only has Julia code, and it includes the
files with JiL code:

```text
module MyPackage
using JiL
include("code.jil")
end
```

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

## Other forms from Scheme

JiL also includes these forms of R7RS: `case`, `cond` with `=>`, `define-syntax`, `define-values`, `delay`, `delay-force`, `do`,
`guard`, `let-values`, `let*-values`, `letrec`, `letrec*`, `parameterize`, `unless` and `when`:

```scheme
julia> (define (kind n)
         (case n
           ((0) 'zero)
           ((1 3 5 7 9) 'odd)
           (else 'other)))
kind (generic function with 1 method)

julia> (map kind (list 0 3 4))
(zero odd other)

julia> (letrec ((is-even (lambda (n) (if (= n 0) true (is-odd (- n 1)))))
                (is-odd (lambda (n) (if (= n 0) false (is-even (- n 1))))))
         (is-even 10))
true

julia> (define-values (q r) (floor/ 17 5))
(3, 2)
```

The expression in `delay` is evaluated only once, when the value of the promise is needed:

```scheme
julia> (let ((p (delay (begin (println "computing") (* 6 7)))))
         (list (force p) (force p)))
computing
(42 42)
```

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
julia> (type Vehicle)

julia> (type (Motorized Vehicle))

julia> (mutable-struct (Car Motorized) (:: speed Float64) name)

julia> (define (distance (:: c Car) hours) (* (. c speed) hours))
distance (generic function with 1 method)

julia> (define c (Car 90 "slow"))
Car(90.0, "slow")

julia> (distance c 2)
180.0
```

`(. c speed)` is a field of an object. It can also be assigned, alone or together with variables:

```scheme
julia> (set! (. c speed) 120)
120

julia> (define old-name "")
""

julia> (set! (old-name (. c name)) (values (. c name) "fast"))
("slow", "fast")

julia> c
Car(120.0, "fast")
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

## The generated Julia code

The string macro `jil` returns the Julia code of a JiL form, without evaluating it:

```jl
julia> jil"(def (f x) (if (> x 0) x (- x)))"
:(f(x) = if x > 0
          x
      else
          -x
      end)
```

To print the code of all forms before they are evaluated, use `JiL.debug_lisp_to_julia[] = true`.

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

```scheme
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



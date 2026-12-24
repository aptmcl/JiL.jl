"""
JiL is a Lisp syntax for Julia. After `using JiL`, an open parenthesis at the beginning of a line starts
a JiL form, e.g., `(+ 1 2)`, in the REPL and in the files that are loaded from then on.
"""
module JiL
using Unicode

export install_jil_parser, restore_julia_parser, @jil_str, @jilm_str, @jilEval_str, @jilLocal_str, @julia_str
include("Runtime.jl")
include("List.jl")
include("Sourced.jl")
include("ToJulia.jl")
include("JiLParser.jl")
include("LangParser.jl")
include("Library.jl")  # The part of the library written in Julia
include("Backtraces.jl")
include("JOS.jl")    # The JiL Object System, written in Julia

install_jil_parser() # Let's have the parser ready
include("Boot0.jil") # Primitive operations (car, cdr, null?, defmacro, etc)
include("Boot1.jil") # Useful macros that use the primitives (cond, macroexpand, etc)
include("Boot2.jil") # More useful macros (define, when, etc)
include("JOS.jil")   # The JiL Object System, the wrappers written in JiL
restore_julia_parser()

# The function is applied to each form of a :toplevel, because Julia does not expand the macros there.
map_toplevel(f, ast) =
  let forms = [f(form) for form in ast.args if !(form isa LineNumberNode)]
    length(forms) == 1 ? forms[1] : Expr(:toplevel, forms...)
  end

as_exception(detail::Exception) = detail
as_exception(message) = Meta.ParseError(message)

# The forms of the text of a string macro, whose syntax errors are reported immediately.
parse_jil_string(str, loc=LineNumberNode(1, :nofile)) =
  let (ast, _) = jil_parse(str, String(something(loc.file, :nofile)), loc.line, 0, :all)
    ends_in_error(ast) ? throw(as_exception(ast.args[end].args[1])) : ast
  end

"""
    jil"forms"

Return the Julia code that corresponds to the JiL forms, without evaluating it. In this code, all macros
are expanded and there are no line numbers. If there are several forms, the result is a `:toplevel`
expression. As the forms are not evaluated, they cannot use the macros that are defined in the same string.

# Example
```julia
jil"(def (f x) (+ x 1))" # :(f(x) = x + 1)
```
"""
macro jil_str(str)
  let expansion(form) = :(clean_expr(@macroexpand($form))),
      forms = map_toplevel(expansion, parse_jil_string(str))
    Meta.isexpr(forms, :toplevel) ? :(Expr(:toplevel, $(forms.args...))) : forms
  end
end

"""
    jilEval"forms"

Evaluate the JiL forms at the top level of the module, just like the ones in a file, and
return the value of the last one.

The definitions are global, even inside a `let`, whose variables the forms cannot use. It
is a syntax error inside a function. See [`@jilLocal_str`](@ref) for these cases.

# Example
```julia
jilEval"(def (twice x) (* 2 x)) (twice 4)" # 8
```
"""
macro jilEval_str(str)
  esc(parse_jil_string(str))
end

"""
    jilLocal"forms"

Evaluate the JiL forms where they are, e.g., inside a Julia function, and return the value
of the last one.

The forms can use and assign the local variables of the Julia code that surrounds them. The
definitions are only visible to the other forms in the same string. Just like in Julia, use
`(global x)` before assigning a global variable `x`.

JiL does not know which are the local variables of Julia. Thus, the ones with the name of a
JiL macro or special form, e.g., `when`, can be used, but not called.

Julia ignores a line break after an opening `\"""`. To have the correct lines in the errors,
start the first form immediately after the quotes.

# Example
```julia
scale(v, n) = jilLocal"(map (lambda (x) (* n x)) v)"
scale([1, 2], 3) # [3, 6]
```
"""
macro jilLocal_str(str)
  let ast = parse_jil_string(str, __source__),
      # The parser wraps each form in a call to a macro that can only be used at toplevel.
      forms = [call.args[end] for call in ast.args if !(call isa LineNumberNode)]
    esc(with_loc(() -> tojulia_local(forms, __module__), __source__))
  end
end

"""
    jilm"forms"

Return the same as [`@jil_str`](@ref), but expanding the forms while the string macro itself is being
expanded. Thus, the macros that the forms use must have been defined before that.
"""
macro jilm_str(str)
  esc(QuoteNode(map_toplevel(form -> clean_expr(macroexpand(__module__, form)), parse_jil_string(str))))
end

"""
    julia"code"

Return the Julia code of the string, without line numbers, to compare it with the one of [`@jil_str`](@ref).
"""
macro julia_str(str)
  esc(QuoteNode(clean_expr(Meta.parse(str))))
end

__init__() = begin
  install_jil_parser() # Let's have the parser ready
  isinteractive() && install_jil_backtraces()
  install_jil_error_hints() # additive, so unconditional
  push!(Base.package_callbacks, register_methods) # See JOS.jl
end
end
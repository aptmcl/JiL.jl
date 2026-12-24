module JiL
using Unicode

export debug_lisp_to_julia, install_jil_parser, restore_julia_parser, tojulia, @jil_str, @jilm_str, @jilEval_str, @julia_str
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

# The toplevel args interleave LineNumberNodes with the parsed forms.
single_form(ast) =
  let forms = ast isa Expr && ast.head == :toplevel ?
                filter(x -> !(x isa LineNumberNode), ast.args) :
                [ast]
    length(forms) == 1 ? forms[1] : nothing
  end

form_exception(form) =
  let detail = form.args[1]
    detail isa Exception ? detail : Meta.ParseError(detail)
  end

# The forms of the text of a string macro, whose syntax errors are reported immediately.
parse_jil_string(str) =
  let (ast, _) = jil_parse(str, "nofile", 0, 0, :all)
    ends_in_error(ast) ? throw(form_exception(ast.args[end])) : ast
  end

macro jil_str(str)
  let ast = parse_jil_string(str),
      form = single_form(ast)
    isnothing(form) ?
      :(clean_expr!((@macroexpand($ast)))) :
      :(clean_expr!((@macroexpand($form))))
  end
end

macro jilEval_str(str)
  esc(parse_jil_string(str))
end

macro jilm_str(str)
  let ast = parse_jil_string(str),
      form = single_form(ast)
    esc(isnothing(form) ?
          QuoteNode(clean_expr!(macroexpand(__module__, ast))) :
          QuoteNode(clean_expr!(macroexpand(__module__, form))))
  end
end


macro julia_str(str)
  esc(QuoteNode(clean_expr!(Meta.parse(str))))
end

macro current_module()
  __module__
end

__init__() = begin
  install_jil_parser() # Let's have the parser ready
  isinteractive() && install_jil_backtraces()
  install_jil_error_hints() # additive, so unconditional
  push!(Base.package_callbacks, register_methods) # See JOS.jl
end
end
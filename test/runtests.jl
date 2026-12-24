using Test

#=
Each file tests a part of JiL and has its own module, so that its definitions do not affect
the others. To run only some of them, use, e.g., Pkg.test("JiL", test_args=["reader", "lists"]).
=#
const test_files =
  ["reader",        # JiLParser.jl
   "parser_hook",   # LangParser.jl
   "compiler",      # ToJulia.jl and Sourced.jl
   "syntax_rules",  # SyntaxRules.jl
   "loops",
   "modules",
   "lists",         # List.jl
   "library",       # Runtime.jl, Library.jl and Boot*.jil
   "r7rs",
   "object_system", # JOS.jl and JOS.jil
   "backtraces",    # Backtraces.jl
   "documentation"] # The docstrings and the README

run_file(name) =
  let mod = Core.eval(Main, :(module $(Symbol(name, "_tests")) end))
    Base.include(mod, joinpath(@__DIR__, "$name.jl"))
  end

let unknown = setdiff(ARGS, test_files)
  isempty(unknown) || error("There are no tests named $(join(unknown, ", ")). The ones that exist are $(join(test_files, ", ")).")
end

@testset "JiL" begin
  @testset "$name" for name in (isempty(ARGS) ? test_files : ARGS)
    run_file(name)
  end
end

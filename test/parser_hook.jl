include("helpers.jl")

@testset "Multi-form parsing" begin
  # Both newline-separated and adjacent Lisp forms must all reach the
  # reader (an off-by-one used to send the second form to the Julia
  # parser, which read (bad-user) as bad - user).
  for text in ["(def (mfp_a) 1)\n(def (mfp_b) 2)", "(+ 1 2)(+ 3 4)"]
    let (ast, _) = JiL.lang_parse(text, "none", 1, 0, :all),
        forms = filter(x -> !(x isa LineNumberNode), ast.args)
      @test length(forms) == 2
      @test all(f -> f isa Expr && f.head === :macrocall, forms)
    end
  end
end

@testset "Mixed Julia and JiL forms" begin
  # With LF line endings, the parenthesis that starts a Lisp form was
  # skipped whenever that form followed Julia code.
  for eol in ["\n", "\r\n"], gap in [eol, eol * eol], ending in ["", eol]
    let text = join(["mjf_x = 1", "(+ 1 2)", "mjf_y = 2", "(+ 3 4)"], gap) * ending,
        (ast, _) = JiL.lang_parse(text, "none", 1, 0, :all),
        forms = filter(x -> !(x isa LineNumberNode), ast.args)
      @test [f.head for f in forms] == [:(=), :macrocall, :(=), :macrocall]
    end
    @test include_string(Here, "mjf_twice(x) = 2x$(gap)(mjf_twice 21)$(ending)") == 42
  end
end

@testset "Non-ASCII text" begin
  # Offsets are in bytes: comparing them to a number of characters used to
  # silently drop the last forms of the text.
  let heads(text) = [f.head for f in JiL.lang_parse(text, "none", 1, 0, :all)[1].args
                     if !(f isa LineNumberNode)],
      accents = "á"^40
    @test heads("nat_s = \"$accents\"\n(+ 1 2)\n(+ 3 4)\nnat_x = 1") ==
          [:(=), :macrocall, :macrocall, :(=)]
    @test heads("(string \"$accents\")\n(+ 1 2)\n(+ 3 4)") == fill(:macrocall, 3)
    @test heads("#lang:jil\n(string \"$accents\")\n(+ 1 2)\n(+ 3 4)") == fill(:macrocall, 3)
    # Whitespace might also need more than one byte.
    @test heads("\u00a0(+ 1 2)\u00a0\n(+ 3 4)\u00a0") == fill(:macrocall, 2)
    @test heads("#lang:jil\n\u00a0(+ 1 2)\u00a0\n(+ 3 4)\u00a0") == fill(:macrocall, 2)
    @test include_string(Here, "nat_f(x) = x\n(nat_f \"$accents\")\n(nat_f 42)") == 42
  end
end

@testset "Line numbers of mixed forms" begin
  let lines(text, lineno=1) = [f.line for f in JiL.lang_parse(text, "none", lineno, 0, :all)[1].args
                               if f isa LineNumberNode]
    for eol in ["\n", "\r\n"]
      @test lines(join(["a = 1", "(+ 1 2)", "b = 2", "c = 3", "", "(+ 3 4)", "d = 4"], eol)) ==
            [1, 2, 3, 4, 6, 7]
      @test lines(join(["", "", "a = 1", "(+ 1 2)"], eol)) == [3, 4]
      @test lines(join(["a = 1", "(+ 1 2)", "b = 2"], eol), 10) == [10, 11, 12]
    end
    # When parsing starts in the middle of the text, lineno is about that point.
    let text = "a = 1\nb = 2\nc = 3"
      @test JiL.lang_parse(text, "none", 1, 6, :all)[1] == JiL.julia_parser(text, "none", 1, 6, :all)[1]
    end
    # Syntax errors in Julia code are also reported in the correct line.
    @test occursin("none:3:", sprint(showerror,
      try
        include_string(Here, "a = 1\n(+ 1 2)\nb = )", "none")
      catch e
        e
      end))
  end
end

@testset "Parser hook" begin
  @testset "Line-initial parentheses inside Julia code" begin
    for eol in ["\n", "\r\n"]
      let eval_julia(lines...) = include_string(Here, join(lines, eol), "none")
        @test eval_julia("hook_s = \"\"\"", "a", "(b)", "\"\"\"", "hook_s") == "a\n(b)\n"
        @test eval_julia("#=", "(println \"comment\")", "=#", "42") == 42
        @test eval_julia("max(1,", "(2+3),", "(4)", ")") == 5
        @test eval_julia("[1,", "(2),", "3]") == [1, 2, 3]
        @test eval_julia("function hook_f(x)", "(x + 1)", "end", "(hook_f 2)") == 3
        # The code might be directly followed by a JiL form.
        @test eval_julia("#=", "(x)", "=#", "(+ 1 1)") == 2
        @test eval_julia("\"\"\"", "(x)", "\"\"\"", "(+ 1 1)") == 2
        @test eval_julia("[1,", "(2)]", "(+ 1 1)") == 2
        for prefix in ["x = 1", "f(x) = x", "\"s\"", "using Test", "x = 1 # c"],
            comment in ["(x) b", "Usage:$eol(hook_main) runs$(eol)(x)", "#=$eol(x)$eol=#$eol(x)"]
          @test eval_julia("(def (hook_main) 'called)", prefix, "#=", comment, "=#", "(hook_main)") == :called
        end
        # JiL forms are still recognized before and after such code.
        @test eval_julia("(def hook_a 1)", "hook_b = [", "(2)]", "(+ hook_a (first hook_b))") == 3
      end
    end
  end
  @testset "Text that ends in a non-ASCII character" begin
    for text in ["α", "x = π", "α = 1\nβ = α", "a = 1 # ã", "[1,\n(2)] # ã"]
      @test Base.parse_input_line(text) == JiL.julia_parser(text, "none", 1, 0, :all)[1]
    end
    @test include_string(Here, "(def hook_g 2)\nα = hook_g\nβ = α") == 2
  end
  @testset "Many line-initial parentheses" begin
    # These took from seconds to minutes when the time was quadratic.
    let n = 3000,
        seconds(text) = @elapsed(@test !JiL.ends_incomplete(JiL.lang_parse(text, "none", 1, 0, :all)[1]))
      seconds("a = [\n(1, 2)]") # compile
      @test seconds("a = [\n" * "(1.0, 2.0),\n"^n * "]") < 5
      @test seconds("module M\n" * "(::T)(x) = x\n"^n * "end") < 5
      @test seconds("f(x) = begin\n(x)\nend\n"^n) < 5
    end
    # Nor can many statements overflow the stack.
    @test length(JiL.lang_parse("x = 1\n"^50000 * "f(\n(1))\n(g 2)", "none", 1, 0, :all)[1].args) ==
          2 * 50002
  end
  @testset "Incomplete Julia code" begin
    for text in ["function f()\n(1)", "x = [1,\n(2)", "\"\"\"\n(a)\n"]
      @test JiL.ends_incomplete(Base.parse_input_line(text))
    end
    @test !JiL.ends_incomplete(Base.parse_input_line("function f()\n(1)\nend"))
    @test error_of(() -> include_string(Here, "hook_c = )\n(+ 1 2)", "none")) isa Base.Meta.ParseError
  end
  @testset "Meta.parse means Julia" begin
    @test Meta.parse("(1, 2)") == Expr(:tuple, 1, 2)
    @test Meta.parse("(1+2)*3") == :((1+2)*3)
    @test_throws Base.Meta.ParseError Meta.parse("(f x) y")
    @test eval_jil("(julia \"(1, 2)\")") == (1, 2)
  end
  @testset "The line of the language" begin
    mktempdir() do dir
      let load(text) = (write(joinpath(dir, "lang.jil"), text); include(joinpath(dir, "lang.jil"))),
          body = "; it's a comment\n(def (lang_f x)\n  (+ x 1))\n(lang_f 1)"
        for eol in ["\n", "\r\n"], mark in ["", "\ufeff"], before in ["", " "], after in ["", " ", "\t "]
          @test load("$mark#lang:$(before)jil$after$eol" * replace(body, "\n" => eol)) == 2
          @test load("$mark#lang:julia$after$(eol)x = (1,$eol(2))[2]") == 2
        end
        @test load("\ufeff(+ 1 2)") == 3
        @test load("\ufeffx = 4\n$body") == 2
        @test isnothing(load("#lang:jil\n"))
        for name in ["lisp", "jil5", "", "jil jil"]
          @test occursin("lang.jil:1: there is no parser for the language `$name`",
                         sprint(showerror, error_of(() -> load("#lang:$name \n(f)"))))
        end
        @test occursin(r"lang.jil:3\b", sprint(showerror, error_of(() -> load("#lang:julia\nx = 1\ny = )"))))
        @test occursin("in line 3", sprint(showerror, error_of(() -> load("\ufeff#lang:jil \n(+ 1 1)\n(g"))))
      end
    end
  end
  @testset "Choosing the parser" begin
    try
      @test restore_julia_parser() === :julia
      @test Base.parse_input_line("(f x)").head === :error
      @test include_string(Here, "(1, 2)", "none") == (1, 2)
      @test install_jil_parser() === :jil
      @test include_string(Here, "(+ 1 2)", "none") == 3
    finally
      install_jil_parser()
    end
    # The forms do not need the names of JiL
    let mod = Core.eval(Here, :(module WithoutJiL end))
      @test include_string(mod, "(def (f x) (if (> x 0) (* x 2) 0))\n(f 4)", "none") == 8
    end
  end
  @testset "Showing the Julia code" begin
    JiL.debug_lisp_to_julia[] = true
    try
      @test occursin("1 + 2", output_of(() -> eval_jil("(+ 1 2)")))
      @test occursin("x + 1", output_of(() -> eval_jil("(define (shown-f x) (when true (+ x 1)))")))
      @test eval_jil("(shown-f 1)") == 2
    finally
      JiL.debug_lisp_to_julia[] = false
    end
  end
  @testset "Text that comes from C" begin
    let eval_c(text) =
          let result = ccall(:jl_eval_string, Ptr{Cvoid}, (Cstring,), text)
            result == C_NULL ? "failed" : unsafe_pointer_to_objref(result)
          end
      @test eval_c("1+1") == 2
      @test eval_c("α = \"ã\"\n(string α \"é\")") == "ãé"
      @test eval_c("#lang:jil \n(+ 1 2)") == 3
    end
  end
  @test_throws MethodError JiL.lang_parse("a", "f", 1)
  @test_throws MethodError JiL.lang_parse("a", "f", 1, 0, :all, (1, 13), nothing)
  # Julia has other information about its code, such as the columns.
  isdefined(Base, :Syntax) && @testset "Julia code with the syntax of Julia" begin
    let parsed(text) = Meta.parseall(text; mod=Here, type=Base.Syntax),
        has_columns(text) = !(parsed(text)[1].source isa LineNumberNode)
      @test all(has_columns, ["x = 1", "\n\nf(x,\n(y)) = 1\ny = 2", "\ufeffx = 1", "#| a\nx = 1"])
      @test has_columns("#lang:julia\nx = 1") && has_columns("\ufeff#lang:julia \r\nx = 1")
      @test !has_columns("x = 1\n(f x)")
      @test Meta.parse("(f x)", raise=false).head === :error
      @test Meta.parse("f(x) + 1") == :(f(x) + 1)
    end
  end
  @testset "Loading a package from source" begin
    mktempdir() do dir
      write(joinpath(dir, "JiLNoPrecompile.jl"),
            "__precompile__(false)\nmodule JiLNoPrecompile\nx = 1\nend\n")
      push!(LOAD_PATH, dir)
      try
        @test Core.eval(Here, :(import JiLNoPrecompile; JiLNoPrecompile.x)) == 1
      finally
        filter!(!=(dir), LOAD_PATH)
      end
    end
  end
end

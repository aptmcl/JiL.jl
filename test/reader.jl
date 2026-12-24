include("helpers.jl")

@testset "Reader delimiters" begin
  @test eval_jil("(list 1 2;two three\n 3)") == list(1, 2, 3)
  @test eval_jil("(let ((x 1)) x;result\n)") == 1
  # At top level, the comment must not become code either.
  @test eval_jil("(def delim-x 7)\ndelim-x;(error \"boom\")\n") == 7
  @test eval_jil("1 2 delim-x(+ 1 1)") == 2
  @test eval_jil("delim-x") == 7
  @test eval_jil("'(a`b)") == eval_jil("'(a `b)")
  @test eval_jil("'(a,b)") == eval_jil("'(a ,b)")
end

@testset "Reader" begin
  read_jil(text) = JiL.strip_sourced(JiL.lisp_read(text)[1])
  syntax_error(text) = try read_jil(text); nothing catch e; e end
  # What the REPL does with the text
  repl_input(text) = Base.parse_input_line(text, filename="REPL")
  # The forms, without their lines and the macro that JiL adds
  forms(text) =
    [Meta.isexpr(form, :macrocall) && form.args[1] == JiL.wrapper_ref ? JiL.strip_sourced(form.args[3]) : form
     for form in JiL.lang_parse(text, "none", 1, 0, :all)[1].args
     if !(form isa LineNumberNode)]

  @testset "Errors" begin
    for (prefix, first_line) in ["#lang:jil\n" => 2, "x = 1\n" => 2, "" => 1],
        (n, (text, line, msg)) in enumerate([
          ("(g 1 1e400)\n(h)", 1, "`1e400` cannot be represented"),
          ("(g\n 1]\n(h)", 2, "expected `)` to close the `(` in line $(first_line + 2), but got `]`"),
          ("(g '\n)\n(h)", 2, "unexpected `)`"),
          ("(g\n \"a\n\\d\")\n(h)", 2, "invalid escape sequence \\d"),
          ("(g\n(h)\n", 1, "incomplete: premature end of input"),
          ("(g\n\"h)\n", 2, "incomplete: unterminated string")])
      let text = "$prefix(def reader-n $n)\n\n$text",
          e = try include_string(Here, text, "err.jl"); nothing catch e; e end
        @test (e isa LoadError, e.file, e.line) == (true, "err.jl", first_line + 1 + line)
        @test occursin(msg, sprint(showerror, e.error))
        # The forms that precede the error are evaluated, except in the REPL
        @test eval_jil("reader-n") == n
        @test Meta.isexpr(repl_input(text), occursin("incomplete", msg) ? :incomplete : :error)
      end
    end
    # The REPL waits for the rest of the text
    for text in ["(f", "(f #| a", "(f \"a", "(f '", "(f #;", "(f #{a", "(f\n[a", "(f #\\", "(f . ", "'(1 2"]
      @test Meta.isexpr(repl_input(text), :incomplete)
    end
    @test Base.incomplete_tag(repl_input("(f \"a")) === :string
    @test Base.incomplete_tag(repl_input("(f #| a")) === :comment
    # An error in Julia code also prevents the evaluation of all forms
    @test Meta.isexpr(repl_input("x = )\n(+ 1 2)"), :error)
    @test Meta.isexpr(repl_input("#lang:none\nx"), :error)
    # The string macros report the errors when they are expanded
    for name in ["jil", "jilm", "jilEval"], text in ["(f ]", "(f"]
      @test error_of(() -> include_string(Here, "$name\"$text\"")).error isa Meta.ParseError
    end
  end

  @testset "Brackets" begin
    for text in [")", "]", "(a ]b)", "(a]", "[a)", "((a] b)", "(f ')", "(a . )", "(a . b c)", "(a . b . c)", "(a #;)", "#(a]", "(a #(b . c))"]
      @test syntax_error(text).head === :error
    end
    @test read_jil("[a (b [c])]") == read_jil("(a (b (c)))")
    @test read_jil("(a . (b c))") == list(:a, :b, :c)
    @test read_jil("(a . b)") == cons(:a, :b)
    @test read_jil("#(a . (b))") == [:a, :b]
    @test read_jil("(. a b)") == list(:., :a, :b)
    # These symbols are data
    @test read_jil("(a #{(}# #{)}# #{.}# b)") == list(:a, Symbol("("), Symbol(")"), :., :b)
    @test read_jil("(a \x03 b)") == list(:a, Symbol("\x03"), :b)
    @test length(read_jil("(" * "a "^200_000 * ")")) == 200_000
  end

  @testset "Comments and quoted forms between forms" begin
    for eol in ["\n", "\r\n"], start in ["", "x = 1$eol"],
        (text, expected) in [
          "(f) ; a b" => [:f],
          "(f); a" => [:f],
          "(f 1);" => [(:f, 1)],
          "; a b$eol(f)$eol; c$eol; d$eol(g)" => [:f, :g],
          "#| a$(eol)(b) c |#$eol(f) #| d |# (g)" => [:f, :g],
          "#| a #| b |# c |#$eol(f)" => [:f],
          "(f)$eol  ; a$eol  (g)" => [:f, :g],
          "'(f 1)$eol`(g)" => [(:quote, (:f, 1)), (:quasiquote, (:g,))]]
      let as_form(x) = x isa Tuple ? list(map(as_form, x)...) : x,
          expected = [x isa Symbol ? list(x) : as_form(x) for x in expected]
        @test forms(start * text)[(isempty(start) ? 1 : 2):end] == expected
        @test forms(start * text * eol * "y = 2")[end] == :(y = 2)
      end
    end
    # Text that is still Julia
    for text in ["c = '('\n'(' == c",
                 "#| echo: false\n#| output: true\nf(1)", # Quarto
                 "x = [1 2\n; 3 4]",
                 "s = \"\"\"\n; a\n#| b |#\n'(c)\n\"\"\"",
                 "function f()\n; x\n#| y |#\nend",
                 "#=\n; a\n'(b)\n=#\nx",
                 "x = 1\n# a\n#=\n; a\n(b)\n=#\ny",
                 "function f(x\n; y=1)\nx\nend",
                 "function f(x,\n(a, b))\nx\nend",
                 "x = 1\nif f(x\n; y=1)\nx\nend",
                 "for i in f(\n#| a |#\nx)\nx\nend",
                 "\"doc\"\nf(x) = 1 # c\n#| d"]
      @test Base.remove_linenums!(Expr(:block, forms(text)...)) ==
            Base.remove_linenums!(Expr(:block, JiL.julia_parser(text, "none", 1, 0, :all)[1].args...))
    end
    @test forms("#| echo: false\n(f 1 #| a |# 2)") == [list(:f, 1, 2)]
    @test forms("x = )\n; y = 2")[end].head === :error
    # A comment does not replace the value of the last form
    for text in ["(+ 1 2) # a", "(+ 1 2) #= a =#", "(+ 1 2) #| a", "(+ 1 2)\n# a\n", "(+ 1 2) ; a", "x = 5\n(+ 1 2)\n# a"]
      @test Core.eval(Here, repl_input(text)) == 3
    end
  end

  @testset "Strings before forms" begin
    for text in ["\"\"\"\n(a) b\n\"\"\"\n(f 1); x = 1", "\"\"\"\n(a) b\n\"\"\"\n(f 1) ; done",
                 "\"\"\"\n(a) b\n\"\"\" # c\n(f 1)"]
      @test forms(text) == ["(a) b\n", list(:f, 1)]
    end
    # A string that documents a Julia definition is still its documentation
    let defs = "\"\"\"\n(a) b\n\"\"\"\nf(x) = 1; y = 2"
      @test forms(defs * "\n(g)") == [JiL.julia_parser(defs, "none", 1, 0, :all)[1].args[end], list(:g)]
    end
  end

  @testset "Lines of the errors of Julia" begin
    for (text, line) in ["function f(x,\n(a, b))\n  z = 1 2\nend" => 3,
                         "function f(x\n; k=1)\n  z = 1 2\nend" => 3,
                         "module M\nfunction f(x,\n(a, b))\nx\nend\nz = 1 2\nend" => 6,
                         "x = 1 2\n(f)" => 1,
                         "x = [\n(1, 2),\n(1 2)]\n(f)" => 3]
      @test occursin("none:$line:", sprint(showerror, forms(text)[end].args[1]))
    end
  end

  @testset "Statements of pasted text" begin
    # The REPL splits the pasted text with Meta.parse
    for comment in ["#| a\ny = 1\n|#\n", "# a\n#| b\ny = 1\n|#\n", "#| a |#\n#= b =#\n#| c\n(y)\n|#\n"]
      let text = comment * "x = 2\nz = 3"
        @test Meta.parse(text, 1) == (:(x = 2), length(comment) + 7)
      end
    end
    @test Meta.parse("#| echo: false\nx = 2") == :(x = 2)
    if VERSION < v"1.14-" # The next ones do not have this function.
      @test ccall(:jl_parse_string, Any, (Ptr{UInt8}, Csize_t, Csize_t, Cint), "x = 2", 5, 0, 1)[1] == :(x = 2)
    end
  end

  @testset "Comments inside forms" begin
    @test read_jil("(a ; c\n\f\n b)") == list(:a, :b)
    @test read_jil("(a #|c||# b)") == list(:a, :b)
    @test read_jil("(a #|##| x |#|# b)") == list(:a, :b)
    @test read_jil("(a #|#|x|#|# b)") == list(:a, :b)
    @test read_jil("(a #;b c)") == list(:a, :c)
    @test read_jil("(a #; (b #;c d) #;\"e\")") == list(:a)
    @test read_jil("(a #;#;b c d)") == list(:a, :d)
    @test read_jil("(a . #;b c)") == cons(:a, :c)
    @test read_jil("(a ;b)\n c)") == list(:a, :c)
  end

  @testset "Characters" begin
    for name in keys(JiL.character_names)
      @test read_jil("(#\\$name a)") == list(JiL.character_names[name], :a)
    end
    # Any character can be read, whatever follows it
    for ch in ['a', 'x', '(', ')', ';', '"', '\'', ' ', '#', '\\', '1', 'é', '∀', '\n']
      @test read_jil("(#\\$ch #\\$ch)") == list(ch, ch)
    end
    for ch in rand(Char, 50)
      isvalid(ch) && @test read_jil("#\\x" * string(UInt32(ch), base=16)) == ch
    end
    @test syntax_error("#\\foo").msg == "unknown character `#\\foo`"
    @test syntax_error("#\\xD800").head === :error
  end

  @testset "Booleans, keywords and unknown syntax" begin
    @test read_jil("(#t #f #true #false)") == list(true, false, true, false)
    @test read_jil("(a #:b)")[2] === JiL.Keyword(:b)
    for text in ["#tru", "#u8(1)", "#S(a)", "#!a", "# a", "#:", "#1", "#1a"]
      @test syntax_error(text).head === :error
    end
    @test eval_jil("(if #false 1 2)") == 2
    # Only one @ belongs to the operator
    @test read_jil(",@@time") == list(Symbol("unquote-splicing"), Symbol("@time"))
  end

  @testset "Datum labels" begin
    @test read_jil("(#0=(a b) #0# #12=c #12# #0#)") == read_jil("((a b) (a b) c c (a b))")
    for text in ["(#0# a)", "#0=(a #0#)", "(#0=a #0=b)"]
      @test syntax_error(text).head === :error
    end
    # Labels belong to a toplevel form
    @test forms("(#0=a #0#)\n(#0=b #0#)") == [list(:a, :a), list(:b, :b)]
  end

  @testset "Numbers" begin
    same(x, y) = typeof(x) === typeof(y) && isequal(x, y)
    # The numbers are the ones of Julia
    for text in ["0", "-1", "9223372036854775807", "9223372036854775808", "170141183460469231731687303715884105728",
                 "1.5", "1.", ".5", "1e3", "1.5e-3", "1f0", "1.5f-3", "5e-324", "1f38"]
      @test same(read_jil(text), eval(Meta.parse(text)))
    end
    for x in Any[rand(Int, 20)..., (randn(20) .* exp10.(rand(-300:300, 20)))..., randn(Float32, 20)...]
      @test same(read_jil(string(repr(x))), x)
    end
    for (text, x) in Any["1d3" => 1e3, "1l3" => 1e3, "1E3" => 1e3, "1s3" => 1f3]
      @test same(read_jil(text), x)
    end
    @test same(read_jil("1e-400"), 0.0)
    @test same(read_jil("-3/6"), -1//2)
    @test same(read_jil("4/2"), 2)
    @test same(read_jil("1/99999999999999999999"), 1//99999999999999999999)
    for text in ["1e400", "1f39", "0/0"]
      @test occursin("cannot be represented", syntax_error(text).msg)
    end
    for (prefix, base) in ["b" => 2, "o" => 8, "d" => 10, "x" => 16], n in [0; rand(Int, 5); rand(-1000:1000, 5); big(2)^130]
      let digits = string(n; base)
        for text in ["#$prefix$digits", "#$prefix$(uppercase(digits))", "#e#$prefix$digits", "#$prefix#e$digits"]
          @test read_jil(text) == n
        end
        @test same(read_jil("#i#$prefix$digits"), Float64(n))
        @test read_jil("#$prefix$digits/$(string(7; base))") == n//7
      end
    end
    @test same(read_jil("#x1e5"), 0x1e5 |> Int)
    @test same(read_jil("#i1/2"), 0.5)
    @test same(read_jil("#e1.5"), 3//2)
    @test same(read_jil("#e.1"), 1//10)
    @test same(read_jil("#e-2.50e1"), -25)
    @test same(read_jil("#e1e10"), 10^10)
    @test read_jil("#e1e30") == big(10)^30
    for text in ["#xfg", "#b12", "#x", "#x1.5", "#e1e999999999", "#ea", "#x#x1", "#b1/0b"]
      @test syntax_error(text).head === :error
    end
    # Symbols that look like numbers
    for text in ["+", "-", "...", "1+", "-a", "1/2/3", "+i", "1e", "1_000", "٣", "1٣"]
      @test read_jil(text) === Symbol(text)
    end
  end

  @testset "Strings" begin
    @test read_jil(raw"""("\u00e9" "\x41" "\0" "\e[1m" "\a\b\f\v\n\t\r")""") ==
          list("é", "A", "\0", "\e[1m", "\a\b\f\v\n\t\r")
    @test read_jil(raw""" "\$ \' \`" """) == "\$ ' `"
    for eol in ["\n", "\r\n"]
      @test read_jil("\"a\\ $eol   b\"") == "ab"
      @test read_jil("\"a\\\\$(eol)b\"") == "a\\\nb"
      @test read_jil("\"a$(eol)b\"") == "a\nb"
    end
    # Any string can be read
    for s in [String(rand(['a', '"', '\\', '\n', '\0', 'é', '\$', ' ', '\u200b', '7'], n)) for n in 0:30]
      @test read_jil(repr(s)) == s
      @test read_jil("(a \"$(escape_string(s))\" b)") == list(:a, s, :b)
    end
    for text in [raw"\d", raw"\x", raw"\q", raw"\u"]
      @test syntax_error("\"$text\"").head === :error
    end
  end

  @testset "Lines" begin
    lines(text, line=1, offset=0) =
      [form.line for form in JiL.lang_parse(text, "none", line, offset, :all)[1].args if form isa LineNumberNode]
    @test lines("x\n\n\n(f 1)\n(g\n 2)\n(h)", 4, 4) == [4, 5, 7]
    @test lines("; a\n(f) ; b\n#| c\n |# (g)\ny = 1") == [2, 4, 5]
    @test lines("#lang:jil\n\n(f \"a\n\")\n(g)") == [3, 5]
  end

  @testset "Long texts" begin
    # All of these took much more when the time was quadratic
    for text in ["#lang:jil\n" * "(f)\n"^50_000,
                 "(f)\n"^50_000,
                 "(f " * "#t "^50_000 * ")",
                 "(f " * "#xff "^50_000 * ")",
                 "#| a\n"^20_000 * "(f)",
                 "#=\n" * "; a\n(b)\n"^30 * "=#\nmodule M\n" * "f(x) = x\n"^2000 * "end",
                 "x = [\n" * "(1, 2),\n"^20_000 * "(1 2)]",
                 "x = [\n" * "(1, 2),\n"^20_000 * "\ny = 1",
                 "(f " * "1"^100_000 * "n)"]
      @test (@elapsed JiL.lang_parse(text, "none", 1, 0, :all)) < 5
    end
  end
end

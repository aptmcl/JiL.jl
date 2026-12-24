include("helpers.jl")

@testset "Compiler" begin
  @testset "Special forms and macros" begin
    eval_jil("(def sf-count 0) (def (sf-next) (set! sf-count (+ sf-count 1)))
              (mutable-struct SfBox (:: content Any))")
    let special_forms = Dict(
          :. => "(. (SfBox 1) content)" => 1,
          :... => "(tuple (... '(1 2)) 3)" => (1, 2, 3),
          :(::) => "(let () (def (:: x Float64) 1) x)" => 1.0,
          :(=) => "(= 1 1 1.0)" => true,
          :and => "(and true (> 2 1))" => true,
          :begin => "(begin 1 2)" => 2,
          :def => "(let () (def (f x) (+ x 1)) (def y 2) (f y))" => 3,
          Symbol("def-values") => "(let () (def-values (x y) (tuple 1 2)) (list y x))" => list(2, 1),
          Symbol("define-syntax") => "(define-syntax sf-ten (syntax-rules () ((_ x) (* 10 x)))) (sf-ten 3)" => 30,
          :defconst => "(defconst sf-constant 1) (list sf-constant (isconst (@__MODULE__) 'sf-constant))" => list(1, true),
          :export => "(module SfExports (export sf-exported) (def sf-exported 1)) (using .SfExports) sf-exported" => 1,
          :for => "(let ((s 0)) (for (x '(1 2 3)) (def y (* x x)) (set! s (+ s y))) s)" => 14,
          :global => "(let ((n 0)) (global (def (sf-tick) (set! n (+ n 1))))) (sf-tick) (sf-tick)" => 2,
          :if => "(if (> 1 2) 'yes 'no)" => :no,
          :julia => "(let ((x 2)) (julia \"x^3 + 1\"))" => 9,
          :kw => "((lambda (x (kw y 2)) (- x y)) 5)" => 3,
          :lambda => "((lambda (x . r) (list x r)) 1 2 3)" => list(1, list(2, 3)),
          :λ => "((λ (x) (* x 2)) 4)" => 8,
          :let => "(let ((x 1) (y 2)) (let ((x y) (y x)) (list x y)))" => list(2, 1),
          Symbol("let*") => "(let* ((x 1) (y (+ x 1))) (list x y))" => list(1, 2),
          Symbol("let-syntax") => "(let-syntax ((m (syntax-rules () ((_ x) (list x x))))) (m 1))" => list(1, 1),
          Symbol("letrec-syntax") => "(letrec-syntax ((m (syntax-rules () ((_) 0) ((_ x y ...) (+ x (m y ...)))))) (m 1 2 3))" => 6,
          Symbol("let-values") => "(let-values (((q r) (floor/ 7 2))) (list q r))" => list(3, 1),
          Symbol("let*-values") => "(let*-values (((a b) (values 1 2)) ((c) (tuple (+ a b)))) c)" => 3,
          :macro => "(macro sf-twice (form) `(begin ,form ,form)) (sf-twice (sf-next)) sf-count" => 2,
          :macroexpand => "(macroexpand (when a b))" => julia"if a b else false end",
          :macroexpand1 => "(macroexpand1 (when a b))" => julia"if a b else false end",
          :macrolet => "(macrolet ((m (x) `(+ ,x 1)) (n (x) `(m (m ,x)))) (n 1))" => 3,
          :module => "(module SfModule (def x 5)) (. SfModule x)" => 5,
          Symbol("module-def") => "(module SfExtended (def (f x) 'any)) (module-def SfExtended (f (:: x Int)) 'int)
                                   (list ((. SfExtended f) 1) ((. SfExtended f) \"\"))" => list(:int, :any),
          Symbol("mutable-struct") => "(let ((b (SfBox 1))) (set! (. b content) 'x) (. b content))" => :x,
          :or => "(or false (> 2 1))" => true,
          :quasiquote => "`(1 ,(+ 1 1) ,@(list 3 4))" => list(1, 2, 3, 4),
          :quote => "'(a (b))" => list(:a, list(:b)),
          :set! => "(let ((x 1)) (set! x (+ x 1)) x)" => 2,
          :struct => "(struct (SfPoint Number) x (:: y Float64)) (list (. (SfPoint 1 2) y) (isa (SfPoint 1 2) Number))" => list(2.0, true),
          Symbol("symbol-macro") => "(def sf-ticks 0) (symbol-macro sf-now (set! sf-ticks (+ sf-ticks 1))) (list sf-now sf-now)" => list(1, 2),
          Symbol("symbol-macrolet") => "(symbol-macrolet ((x 'foo)) (list x (let ((x 'bar)) x)))" => list(:foo, :bar),
          Symbol("syntax-error") => "(let-syntax ((m (syntax-rules () ((_ x) x) ((_ x y) (syntax-error \"wrong\" y))))) (m 1))" => 1,
          :try => "(try (error \"a\") e (. e msg))" => "a",
          :tuple => "(tuple 1 'a)" => (1, :a),
          :type => "(type SfShape) (type (SfRound SfShape)) (nameof (supertype SfRound))" => :SfShape,
          :using => "(using Dates) (string (Day 2))" => "2 days",
          :values => "(values 1 2)" => (1, 2),
          :vect => "(vect 1 2.5)" => [1.0, 2.5]),
        macros = Dict(
          :case => "(case 3 ((1 2) 'small) ((3) 'three) (else 'large))" => :three,
          :cond => "(cond ((assv 2 '((1 a) (2 b))) => cadr) (else 'none))" => :b,
          :defclass => "(defclass SfClass () ((a :initform 1 :reader sf-a :writer sf-set-a!))) (class-name SfClass)" => :SfClass,
          :defgeneric => "(defgeneric sf-generic (x)) (length (generic-methods sf-generic))" => 0,
          :define => "(define (sf-sum . numbers) (apply + numbers)) (sf-sum 1 2 3)" => 6,
          Symbol("define-values") => "(define-values (sf-q sf-r) (truncate/ -7 2)) (list sf-q sf-r)" => list(-3, -1),
          :defmacro => "(defmacro (sf-list . forms) `(list ,@(reverse forms))) (sf-list 1 2 3)" => list(3, 2, 1),
          :defmethod => "(defclass SfOther () ()) (defmethod sf-method ((x SfOther)) 'other) (sf-method (new SfOther))" => :other,
          :delay => "(let ((n 0)) (let ((p (delay (begin (set! n (+ n 1)) n)))) (list (force p) (force p))))" => list(1, 1),
          Symbol("delay-force") => "(force (delay-force (delay 3)))" => 3,
          :do => "(do ((i 0 (+ i 1)) (l '() (cons i l))) ((= i 3) l))" => list(2, 1, 0),
          :guard => "(guard (e ((symbol? e) (list 'caught e))) (raise 'oops))" => list(:caught, :oops),
          :letrec => "(letrec ((f (lambda (n) (if (= n 0) 'done (g (- n 1))))) (g (lambda (n) (f n)))) (f 3))" => :done,
          Symbol("letrec*") => "(letrec* ((a 1) (b (+ a 1))) (list a b))" => list(1, 2),
          :parameterize => "(def sf-p (make-parameter 1)) (list (parameterize ((sf-p 2)) (sf-p)) (sf-p))" => list(2, 1),
          :unless => "(unless (> 1 2) 1 2)" => 2,
          :when => "(when (> 2 1) 1 2)" => 2),
        is_internal(name) = startswith(String(name), "%") || name in (Symbol("jos-method"), Symbol("define-lisp-names")),
        jil_macros = [name for (name, def) in JiL.JiL_scope.defs if !isnothing(JiL.macro_or_nothing(def))]
      # A new one needs an example here
      @test issetequal(keys(special_forms), filter(!is_internal, JiL.special_forms))
      @test issetequal(keys(macros), filter(!is_internal, jil_macros))
      @testset "$name" for (name, (text, value)) in merge(special_forms, macros)
        @test eval_jil(text) == value
      end
      @test all(name -> Base.Docs.hasdoc(JiL, name), keys(macros))
    end
  end
  @testset "Documentation" begin
    let docs_of(name, mod=Here) =
          let docs = get(Base.Docs.meta(mod), Base.Docs.Binding(mod, name), nothing)
            isnothing(docs) ? [] : collect(values(docs.docs))
          end
      for (name, text) in ["doc-f" => "(def (doc-f x) \"D\" x)",
                           "doc-g" => "(define (doc-g x . r) \"D\" (def y x) (list y r))",
                           "doc-v" => "(def doc-v \"D\" 1)",
                           "doc-w" => "(define doc-w \"D\" 1)",
                           "doc-t" => "(def (:: doc-t Int) \"D\" 1)",
                           "doc-c" => "(defconst doc-c \"D\" 1)",
                           "doc-h" => "(defconst (doc-h x) \"D\" x)",
                           "doc-curried" => "(def ((doc-curried x) y) \"D\" (+ x y))",
                           "doc-m" => "(macro doc-m (x) \"D\" x)",
                           "doc-n" => "(defmacro (doc-n x) \"D\" (def y x) y)",
                           "doc-sm" => "(symbol-macro doc-sm \"D\" (+ 1 2))",
                           "doc-time" => "(@time (def (doc-time x) \"D\" x))",
                           "doc-assert" => "(try (@assert (define doc-assert \"D\" true)) e (throw e))",
                           "doc-inbounds" => "(try (@inbounds (define doc-inbounds \"D\" 3)) e (throw e))",
                           "DocS" => "(struct DocS \"D\" x)",
                           "DocM" => "(mutable-struct (DocM Number) \"D\" x)",
                           "DocE" => "(struct DocE \"D\")",
                           "DocT" => "(type DocT \"D\")",
                           "DocU" => "(type (DocU DocT) \"D\")",
                           "doc-global" => "(let ((n 0)) (global (def (doc-global) \"D\" n)))",
                           "doc-i" => "(@inline (define (doc-i x) \"D\" x))",
                           "DocK" => "(@kwdef (struct DocK \"D\" (:: x Int)))",
                           "doc-eval" => "(@eval (def doc-eval \"D\" 1))",
                           "doc-try" => "(try (def (doc-try) \"D\" 1) e e)",
                           "doc-begin" => "(begin (define (doc-begin) \"D\" 1) (define doc-other 1))"]
        eval_jil(text)
        @test [join(doc.text) for doc in docs_of(Symbol(name))] == ["D"]
      end
      # The value of a definition is the function or the value of the variable
      @test eval_jil("(def (doc-value x) \"D\" x)") === getglobal(Here, Symbol("doc-value"))
      @test eval_jil("(list (doc-g 1 2) ((doc-curried 1) 2) (doc-m 3) (doc-n 4) (. (DocS 5) x) (doc-global) (doc-i 6))") ==
            list(list(1, list(2)), 3, 3, 4, 5, 0, 6)
      @test all(name -> isconst(Here, Symbol(name)), ["doc-c", "doc-h"])
      # The value of a macro call is also the same
      @test eval_jil("(isa (@elapsed (def doc-elapsed \"D\" 3)) Float64)")
      @test eval_jil("(macrolet ((m (x) x)) (isa (@elapsed (define doc-elapsed2 \"D\" 3)) Float64))")
      # Each method has its documentation
      eval_jil("(try (begin (define (doc-ms (:: x Int)) \"A\" 1) (define (doc-ms (:: x String)) \"B\" 2)) e e)
                (global (define (doc-ms (:: x Symbol)) \"C\" 3))
                (define (doc-ms (:: x Float64) (kw y 1)) \"E\" 3)")
      @test sort([join(doc.text) for doc in docs_of(Symbol("doc-ms"))]) == ["A", "B", "C", "E"]
      # With several levels
      @test eval_jil("(let ((n 1)) (global (@inline (define (doc-level x) \"L\" (+ x n)))) (doc-level 1))") == 2
      @test eval_jil("(@inline (@noinline (def (doc-level2 x) \"L\" x))) (doc-level2 2)") == 2
      @test eval_jil("(@time (global (def (doc-level3 x) \"L\" x))) (doc-level3 3)") == 3
      for name in ["doc-level", "doc-level2", "doc-level3"]
        @test [join(doc.text) for doc in docs_of(Symbol(name))] == ["L"]
      end
      # The definitions that do not happen are not documented
      @test eval_jil("(@macroexpand (defconst doc-none \"D\" 1))") isa Expr
      @test eval_jil("(@macroexpand (def (doc-none (:: x Undefined)) \"D\" 1))") isa Expr
      @test isempty(docs_of(Symbol("doc-none")))
      # The fields cannot be documented
      @test eval_jil("(let ((b (Ref 1))) (global (define doc-ref b)) (. b x))") == 1
      @test eval_jil("(define (. doc-ref x) \"D\" 5) (. doc-ref x)") == 5
      # An explicit @doc
      @test_logs (:warn, r"Replacing docs") eval_jil("(@doc \"X\" (@inline (def (doc-explicit2 x) \"Y\" x)))")
      @test_logs (:warn, r"Replacing docs") eval_jil("(@doc \"X\" (@kwdef (struct DocX \"Y\" (:: x Int))))")
      @test eval_jil("(list (doc-explicit2 1) (. (DocX (kw x 2)) x))") == list(1, 2)
      @test eval_jil("(@doc \"X\" (define (doc-explicit x) x)) (doc-explicit 1)") == 1
      @test [join(doc.text) for doc in docs_of(Symbol("doc-explicit"))] == ["X"]
      @test_logs (:warn, r"Replacing docs") eval_jil("(@doc \"X\" (define (doc-twice x) \"Y\" x))")
      @test eval_jil("(doc-twice 1)") == 1
      # A single string is the value, and not the documentation
      for text in ["(def doc-text \"a\")", "(def (doc-text2) \"a\") (doc-text2)", "(define (doc-text3) \"a\") (doc-text3)",
                   "(macro doc-text4 () \"a\") (doc-text4)", "(symbol-macro doc-text6 \"a\") doc-text6", "(defmacro (doc-text5) \"a\") (doc-text5)"]
        @test eval_jil(text) == "a"
      end
      @test isempty(docs_of(Symbol("doc-text")))
      # The internal definitions cannot be documented
      @test eval_jil("(let () (define (doc-local x) \"D\" x) (macro doc-local2 () \"D\" 2) (list (doc-local 1) (doc-local2)))") == list(1, 2)
      @test_throws "symbol-macro" eval_jil("(symbol-macro doc-bad 1 2)")
      @test_throws "Incorrect number of arguments to def" eval_jil("(def (doc-bad x) \"a\" \"b\" x)")
      # With the location of the definition
      let mod = Core.eval(Here, :(module Documented using JiL; end))
        include_string(mod, "(def a 1)\n\n(define (f x)\n  \"First line.\n\nThird line.\"\n  x)", "documented.jl")
        let doc = only(docs_of(:f, mod))
          @test (basename(doc.data[:path]), doc.data[:linenumber]) == ("documented.jl", 3)
          @test join(doc.text) == "First line.\n\nThird line."
          @test occursin("Third line.", string(eval_jil("(@doc f)", mod)))
        end
      end
    end
  end
  @testset "Consing onto macro arguments" begin
    eval_jil("(macro sum-of (args) (cons '+ args))
              (macro sum-of-2 (args) `(+ ,@args))")
    @test eval_jil("(sum-of (1 2 3))") == 6
    @test eval_jil("(sum-of-2 (1 2 3))") == 6
  end
  @testset "Code of several forms" begin
    @test jil"(def a 1) (if a b c)" == jilm"(def a 1) (if a b c)" == Expr(:toplevel, julia"a = 1", julia"if a b else c end")
    @test jil"(when x y)" == jilm"(when x y)" == julia"if x y else false end"
  end
  @testset "Forms with locations are lists" begin
    let loc = LineNumberNode(1),
        functions = [head, tail, first, last, reverse, length, isempty, firstindex, lastindex, eltype, collect,
                     hash, string, car, cdr, l -> l[end], l -> map(string, l), l -> filter(!=(1), l), l -> foldl(-, l),
                     l -> convert(Vector{eltype(l)}, l), l -> append(l, l), l -> cons(0, l), l -> l == list(1), l -> isequal(l, list(1))]
      for l in [list(1), list(1, 2, 3), list(:a, "b", list(1)), list(list(1), list(2)), list(3, 1.5, 1)],
          f in (all(e -> e isa Number, l) ? functions : functions[1:15])
        @test isequal(f(JiL.sourced(l, loc)), f(l))
      end
      for l in [list(1), list(1, 2)]
        let s = JiL.sourced(l, loc)
          @test s == s && s == l && l == s
          @test s != nil && nil != s && s != list(2) && list(2) != s
          @test s != 1 && 1 != s && s != cons(1, 2) && cons(1, 2) != s
          @test ismissing(s == missing) && ismissing(missing == s) && s != WeakRef(1)
        end
      end
      @test eval_jil("(macro src-last (l) (last l)) (macro src-rev (l) (cons 'list (reverse l)))
                      (list (src-last (1 2 3)) (src-rev (1 2 3)))") == list(3, list(3, 2, 1))
    end
    # These would discard code that Julia already compiled.
    @test which(==, (JiL.Sourced, Any)).module !== JiL
    @test which(==, (Any, JiL.Sourced)).module !== JiL
    @test isempty(detect_ambiguities(JiL))
  end
  @testset "Forms inside Julia code" begin
    let eval_julia(text) = include_string(Here, text, "local.jl")
      @testset "$text" for (text, value) in [
          "f(n) = jilLocal\"(+ n 1)\"\nf(4)" => 5,
          "n = 1000\nlet n = 5; jilLocal\"(+ n 1)\" end" => 6,
          "f(v, n) = jilLocal\"(map (lambda (x) (* n x)) v)\"\nf([1, 2], 3)" => [3, 6],
          "f(; k=2) = [jilLocal\"(* k i)\" for i in 1:3]\nf()" => [2, 4, 6],
          "f(n) = (jilLocal\"(set! n (+ n 1))\"; n)\nf(4)" => 5,
          "f(a, b) = (jilLocal\"(set! (a b) (values b a))\"; (a, b))\nf(1, 2)" => (2, 1),
          "f(n) = (jilLocal\"(def n 7) (set! n 8)\"; n)\nf(4)" => 4,
          "f(n) = (jilLocal\"(def loc_m n)\"; @isdefined loc_m)\nf(4)" => false,
          "loc_g = 1\nf() = jilLocal\"(global loc_g) (set! loc_g 5)\"\nf()\nloc_g" => 5,
          "loc_g = 1\nf() = jilLocal\"(set! loc_g 5)\"\nf()\nloc_g" => 1,
          "f(x) = jilLocal\"(global (def loc_h x))\"\nf(4)\nloc_h" => 4,
          "f(x) = jilLocal\"(macro dbl (y) `(* 2 ,y)) (dbl (dbl x))\"\nf(3)" => 12,
          "f(x) = jilLocal\"(define (sq x) (* x x)) (cond ((< x 2) 0) (else (+ (sq x) 1)))\"\nf(3)" => 10,
          "f(n) = jilLocal\"(let loop ((i 0) (s 0)) (if (< i n) (loop (+ i 1) (+ s i)) s))\"\nf(5)" => 10,
          "f(round, x) = jilLocal\"(round x)\"\nf(string, 1.6)" => "1.6",
          "f(x) = jilLocal\"(round x)\"\nf(1.6)" => 2,
          "f() = jilLocal\"\"\nf()" => nothing,
          "jilLocal\"(def loc_t 1) (+ loc_t 1)\"" => 2,
          "jilEval\"(def loc_e 1) (+ loc_e 1)\"\nlet loc_e = 5; jilEval\"loc_e\" end" => 1]
        # Each one has its own module
        @test include_string(Core.eval(Here, :(module $(gensym(:LocalForms)); using JiL; end)), text, "local.jl") == value
      end
      @test_throws "is not closed" eval_julia("f(x) = jilLocal\"(+ x\"")
      @test_throws "top level" eval_julia("f(x) = jilLocal\"(module m)\"")
      @test_throws "if requires 3 arguments" eval_julia("loc_x() = jilLocal\"(global (macro loc_mm (x) x)) (if)\"")
      # A form that fails defines nothing
      let scope = JiL.find_or_create_JiL_scope(Here)
        @test !haskey(scope.defs, :loc_mm) && isempty(scope.lifted_forms) && !isdefined(Here, :loc_mm)
      end
      # Without a file
      @test Core.eval(Here, Expr(:macrocall, Symbol("@jilLocal_str"), nothing, "(+ 1 2)")) == 3
      for (text, line) in ["loc_f(x) = jilLocal\"(sqrt (- x 100))\"" => 1,
                           "loc_f(x) =\n  jilLocal\"(def y x)\n(for (i (list y))\n (let* ((z i))\n(sqrt (- z 100))))\"" => 5]
        eval_julia(text)
        let frames = try Base.invokelatest(Here.loc_f, 1) catch; stacktrace(catch_backtrace()) end
          @test any(f -> basename(String(f.file)) == "local.jl" && f.line == line, frames)
          @test !any(f -> basename(String(f.file)) == "ToJulia.jl", frames)
        end
      end
      @test occursin("local.jl:3", sprint(showerror, error_of(() -> eval_julia("\n\nf(x) = jilLocal\"(if)\""))))
    end
  end
  @testset "Locations are the ones of the user" begin
    let
      files(ast) = Symbol[]
      files(ast::LineNumberNode) = [ast.file]
      files(ast::Expr) = collect(Symbol, Iterators.flatmap(files, ast.args))
      for text in ["(let ((a 1)) a)", "(let* ((a 1) (b a)) b)", "(letrec ((f (lambda (x) x))) (f 1))",
                   "(let-values (((a b) (values 1 2))) a)", "(for (x (list 1 2)) x)", "(let loop ((i 0)) (if (< i 3) (loop (+ i 1)) i))",
                   "(do ((i 0 (+ i 1))) ((> i 3) i) i)", "(case 1 ((1) 2) (else 3))", "(guard (e (true 1)) (error \"a\"))",
                   "(module-def Base (loc_q x) x)", "(struct loc_s a b)", "(mutable-struct loc_s a b)"]
        @test all(==(:var"user.jl"), files(macroexpand(Here, JiL.lang_parse(text, "user.jl", 1, 0, :all)[1].args[end])))
      end
      # The step of a do comes from the macro and not from the user.
      include_string(Here, "(def (loc_do)\n(do ((i 0 (+ i 'a)))\n((> i 3))\n(list i)\n(list i)))", "user.jl")
      let frames = try Base.invokelatest(Here.loc_do) catch; stacktrace(catch_backtrace()) end
        @test first(f for f in frames if basename(String(f.file)) == "user.jl").line == 2
      end
    end
  end
  @testset "Typed parameters are local" begin
    @test eval_jil("(def typed-g 0)
                    (def (typed-f (:: typed-g Int)) (begin (set! typed-g (+ typed-g 1)) typed-g))
                    (list (typed-f 5) typed-g)") == list(6, 0)
    @test eval_jil("(macro shadowed (x) 99)
                    (def (call-typed (:: shadowed Function)) (shadowed 1))
                    (call-typed (lambda (x) (+ x 1)))") == 2
  end
  @testset "Local macros in macro expansions" begin
    @test eval_jil("(def (lm-1 x) (when true (macrolet ((q (z) `(+ ,z 1))) (q x))))
                    (lm-1 7)") == 8
    @test eval_jil("(def (lm-2) (when true (macrolet ((q (z) `(+ ,z 1))) (q 3))))
                    (lm-2)") == 4
    @test eval_jil("(define (lm-3 x)
                      (define (inner y) (macrolet ((q (z) `(+ ,z 1))) (q y)))
                      (inner x))
                    (lm-3 1)") == 2
    @test eval_jil("(def lm-k 999)
                    (let ((lm-k 1)) (when true (macrolet ((q (z) z)) (q lm-k))))") == 1
    @test eval_jil("(def (lm-4 x) (when true (symbol-macrolet ((y (+ x 1))) y)))
                    (lm-4 1)") == 2
    @test eval_jil("(def (lm-5 (kw x (when true (macrolet ((q () 3)) (q))))) x)
                    (list (lm-5) (lm-5 1))") == list(3, 1)
    # The expansion tools must also see the local macros.
    @test eval_jil("(macroexpand (let ((y 1)) (when true (macrolet ((q (z) `(+ ,z 1))) (q y)))))") isa Expr
    @test occursin("y + 1", string(jil"(let ((y 1)) (when true (macrolet ((q (z) `(+ ,z 1))) (q y))))"))
  end
  @testset "Functions without parameters have a local scope" begin
    @test eval_jil("(def (np-dbl x) (* 2 x))
                    (def (np-1) (begin (macro np-dbl (x) 42) (np-dbl 1)))
                    (list (np-dbl 5) (np-1))") == list(10, 42)
    @test eval_jil("(def (np-2) (begin (def np-v 1) (set! np-v 2) np-v)) (np-2)") == 2
    @test !isdefined(Here, Symbol("np-v"))
    @test eval_jil("(def np-counter 0)
                    (def (np-inc) (set! np-counter (+ np-counter 1)))
                    (np-inc) (np-inc)
                    np-counter") == 2
  end
  @testset "Globals defined inside functions" begin
    @test eval_jil("(def (gl-init) (global (def gl-v 1)))
                    (gl-init)
                    (def (gl-inc) (set! gl-v (+ gl-v 1)))
                    (gl-inc)
                    gl-v") == 2
    @test eval_jil("(def (gl-set a) (begin (global gl-w) (def gl-w a) gl-w))
                    (gl-set 5)
                    (def (gl-change) (set! gl-w 6))
                    (gl-change)
                    gl-w") == 6
    @test eval_jil("(macro gl-m (a) `(+ ,a 100))
                    (def (gl-use) (begin (global gl-m) 1))
                    (gl-m 3)") == 103
    # The definition might come from a macro, such as define.
    for (i, (start, stop)) in enumerate([("(define (gl-d1) ", ") (gl-d1)"), ("((lambda () ", "))"),
                                         ("(define (gl-d3 a) ", ") (gl-d3 1)"), ("(let () ", ")")])
      @test eval_jil("$start(global (define gl-x$i 1))$stop
                      (define (gl-y$i) (set! gl-x$i (+ gl-x$i 1)))
                      (gl-y$i)
                      gl-x$i") == 2
    end
    # Definitions in the initial value are still local.
    @test eval_jil("(def gl-loc 1)
                    (def (gl-f a) (global (def gl-r (begin (def gl-loc a) (set! gl-loc (+ gl-loc 1)) gl-loc))))
                    (gl-f 6)
                    (list gl-loc gl-r)") == list(1, 7)
  end
  @testset "Toplevel try" begin
    @test eval_jil("(def try-v 100)
                    (guard (e (else 'err)) (def try-v 1) (when true (macrolet ((k () 'try-v)) (k))))") == 1
    @test eval_jil("(try (def try-w 1) e 0) (set! try-w 2) try-w") == 2
    @test eval_jil("(try (macro try-m (x) `(+ ,x 1)) e 0) (try-m 3)") == 4
  end
  @testset "Bodies with several forms" begin
    @test eval_jil("(def body-l (vect 0))
                    ((lambda (x) (push! body-l x) (* x 2)) 5)") == 10
    @test eval_jil("body-l") == [0, 5]
    @test eval_jil("(for (i (vect 1 2)) (push! body-l i) (push! body-l (* i 10))) body-l") ==
          [0, 5, 1, 10, 2, 20]
    @test eval_jil("(macro two-forms (x) (push! body-l 7) `(+ ,x 1)) (two-forms 1)") == 2
    @test last(eval_jil("body-l")) == 7
    for text in ["(if true 1)", "(if true 1 2 3)", "(lambda (x))",
                 "(set! body-l)", "(set! body-l 1 2)", "(try 1 e 2 3)", "(module-def Base (sin (:: x String)))"]
      @test occursin("requires", sprint(showerror, error_of(() -> eval_jil(text))))
    end
  end
  @testset "Named let" begin
    @test eval_jil("(def (nl-step n) (* n 10))
                    (let nl-step ((n (nl-step 1))) (list 'got n))") == list(:got, 10)
    @test eval_jil("(let max ((m (max 1 2)) (l '(5 9)))
                      (if (null? l) m (max (if (> (car l) m) (car l) m) (cdr l))))") == 9
  end
  @testset "Compound parameters before a dotted rest" begin
    eval_jil("(def (dotted a (kw b 2) . rest) (list a b rest))")
    @test eval_jil("(dotted 1)") == eval_jil("(list 1 2 '())")
    @test eval_jil("(dotted 1 5 6 7)") == eval_jil("(list 1 5 '(6 7))")
    @test eval_jil("((lambda ((:: a Int) . rest) (list a rest)) 1 2)") == eval_jil("'(1 (2))")
  end
  @testset "Types and fields" begin
    let mod = Core.eval(Here, :(module TypesAndFields using JiL; end)),
        run(form) = include_string(mod, form),
        value(name) = Base.invokelatest(getglobal, mod, name)
      run("(type Shape) (type (Round Shape)) (type Oval Round)
           (struct (Circle Round) (:: radius Float64) name)
           (mutable-struct Account (:: balance Int) log)
           (mutable-struct (Ball Round) x)")
      @test value(:Circle) <: value(:Round) <: value(:Shape)
      @test supertype(value(:Oval)) === value(:Round)
      @test fieldtypes(value(:Circle)) == (Float64, Any)
      @test !ismutabletype(value(:Circle)) && ismutabletype(value(:Account)) && value(:Ball) <: value(:Round)
      @test run("(let ((c (Circle 1 'c))) (list (. c radius) (. c name)))") == list(1.0, :c)
      # Fields can be assigned, and are not variables
      @test run("(def account (Account 1 '()))
                 (define (deposit! a n) (set! (. a balance) (+ (. a balance) n)) (set! (. a log) (cons n (. a log))) a)
                 (deposit! account 2)
                 (list (. (deposit! account 3) balance) (. account log))") == list(6, list(3, 2))
      @test run("(define (. account balance) 7) (def (. account log) 8) (list (. account balance) (. account log))") == list(7, 8)
      @test run("(let ((n 0)) (set! ((. account balance) n) (values 1 2)) (list (. account balance) n))") == list(1, 2)
      @test !isdefined(mod, :balance)
      for (form, message) in ["(struct Wrong 1)" => "1 is not a variable",
                              "(struct Wrong (. a b))" => "is not a field",
                              "(struct (Wrong Shape Round) a)" => "struct requires 2 arguments but got 3",
                              "(type Wrong Shape Round)" => "Can only have one supertype",
                              "(type (Wrong Shape) Round)" => "Can only have one supertype",
                              "(type (Wrong))" => "type requires 2 arguments but got 1"]
        @test occursin(message, sprint(showerror, error_of(() -> run(form))))
      end
    end
  end
  @testset "Variables with types" begin
    # Everywhere, the type converts the value, as in Julia
    for (form, result) in [
        "(let (((:: x Int) 1.0) (y 2.0)) (set! x 3.0) (list x y))" => (3, 2.0),
        "(let* (((:: x Int) 1.0) ((:: y Float64) x)) (list x y))" => (1, 1.0),
        "(let-values ((((:: a Int) b) (values 1.0 2.0)) (c 3)) (list a b c))" => (1, 2.0, 3),
        "(let () (define (:: x Int) 1.0) (set! x 2.0) (list x))" => (2,),
        "(let () (define-values ((:: x Int) y) (values 1.0 2.0)) (list x y))" => (1, 2.0),
        "(let ((r '())) (for ((:: x Int) (vector 1.0 2.0)) (set! r (cons x r))) r)" => (2, 1),
        "(do (((:: i Int) 0.0 (+ i 1.0)) ((:: j Int) 5.0)) ((= i 2) (list i j)))" => (2, 5),
        # A loop, a function, and both
        "(let loop (((:: i Int) 0.0) (r '())) (if (= i 2) r (loop (+ i 1.0) (cons i r))))" => (1, 0),
        "(let loop (((:: i Int) 0.0)) (if (= i 2) '() (cons i (loop (+ i 1.0)))))" => (0, 1),
        "(let loop (((:: i Int) 0.0)) (cond ((= i 3) (list i)) ((= i 1) (cons i (loop 2.0))) (else (loop (+ i 1.0)))))" => (1, 3),
        "(letrec (((:: n Int) 0.0) (inc (lambda () (set! n (+ n 1.0)) n))) (inc) (list (inc)))" => (2,),
        "(letrec* ((inc (lambda () (+ x 1))) ((:: x Int) 1.0)) (list (inc)))" => (2,),
        "(let ((x 1)) (list (:: x Int)))" => (1,)]
      let value = eval_jil(form)
        @test Tuple(value) === result
      end
    end
    @test_throws "expected String, got a value of type Int64" eval_jil("(:: 1 String)")
    let mod = Core.eval(Here, :(module TypedGlobals using JiL; end)),
        run(form) = include_string(mod, form)
      run("(def (:: a Int) 1.0) (defconst (:: b Int) 2.0) (define-values ((:: c Int) d) (values 3.0 4.0))
           (global (def (:: e Int) 5.0)) (try (def (:: f Int) 6.0) e false)
           (let () (global (define-values ((:: g Int) h) (values 7.0 8.0))))
           (define (change!) (set! a 9.0))")
      @test run("(tuple a b c d e f g h)") === (1, 2, 3, 4.0, 5, 6, 7, 8.0)
      @test run("(begin (change!) a)") === 9
      @test occursin("set! cannot change the type of a", sprint(showerror, error_of(() -> run("(set! (:: a Int) 1)"))))
      @test run("(define (f1 (:: x Int) (kw (:: y Float64) 2.0) (... (:: zs Int))) (list x y zs)) (list (f1 1) (f1 1 3.0 4 5))") ==
            list(list(1, 2.0, list()), list(1, 3.0, list(4, 5)))
      @test_throws "no method matching f1(::Int64, ::Int64)" run("(f1 1 2)")
    end
  end
  @testset "Places" begin
    @test eval_jil("(let-values (((a b) (values 1 2)) ((c d) (values 3 4)) (e 5) (f 6)) (list a b c d e f))") == list(1:6...)
    @test eval_jil("(let-values ((() (values)) (a 1)) a)") == 1
    # The initial value was once confused with the names after a list
    @test eval_jil("(let-values (((a b) (values 1 2)) (c 3) (d 4)) (set! c 5) (list a b c d))") == list(1, 2, 5, 4)
    for (form, message) in ["(let ((3 4)) 1)" => "3 is not a variable",
                            "(let (((:: (a b) Int) 4)) 1)" => "(a b) is not a variable",
                            "(let (((:: a) 4)) 1)" => ":: requires 2 arguments but got 1",
                            "(let-values (((a (... b)) (values 1 '(2 3)))) b)" => "(... b) is not a variable",
                            "(define-values (a (... b)) (values 1 2 3))" => "(... b) is not a variable",
                            "(lambda ((a b)) 1)" => "(a b) is not a parameter",
                            "(lambda (3) 1)" => "3 is not a parameter"]
      @test occursin(message, sprint(showerror, error_of(() -> eval_jil(form))))
    end
  end
  @testset "Generated code does not depend on the variables around it" begin
    for (form, result) in ["((lambda (list) `(a ,list)) 1)" => "(a 1)",
                           "((lambda (cons append) `(a ,cons ,@append (b ,cons) . c)) 1 '(2))" => "(a 1 2 (b 1) . c)",
                           "((lambda (list cons append) `(,@list `(,cons ,',append))) '(1) 2 3)" => "(1 (quasiquote ((unquote cons) (unquote (quote 3)))))",
                           "((lambda list (length list)) 1 2 3)" => "3",
                           "(let () (define (f list . cons) `(,list . ,cons)) (f 1 2))" => "(1 2)",
                           "(let ((list 1)) (define (f . list) list) (f 1 2))" => "(1 2)"]
      @test string(eval_jil(form)) == string(eval_jil("'$result"))
    end
    # But the calls that the user writes do
    @test eval_jil("(let ((list +)) `(a ,(list 1 2)))") == list(:a, 3)
  end
  @testset "Names of special forms" begin
    # The forms are found among the methods of the compiler
    @test JiL.special_forms ⊇ [:if, :def, Symbol("set!"), Symbol("let-values"), :., :(::), :(=)]
    @test issubset([JiL.function_forms..., JiL.toplevel_forms...], JiL.special_forms)
    for form in ["(def (type x) 1)", "(define (for . x) 1)", "(macro begin (x) 99)", "(defmacro (if x) 99)", "(struct let x)",
                 "(let () (define (if x) x) 1)", "(macrolet ((begin (x) 1)) 1)"]
      @test occursin("is a special form, so it cannot be redefined", sprint(showerror, error_of(() -> eval_jil(form))))
    end
    # Variables are not a problem
    @test eval_jil("(let ((type 1) (for 2) (if 3)) (if (= type 1) (list type for if) 0))") == list(1, 2, 3)
    # The forms that look like functions use the definition of the user
    @test eval_jil("(let ((= (lambda (a b) 'mine))) (= 1 1))") == :mine
    @test eval_jil("((lambda (values tuple) (list (values 1) (tuple 2 3))) list +)") == list(list(1), 5)
    @test eval_jil("(macrolet ((values (x) `(list ,x ,x))) (values 1))") == list(1, 1)
    # A symbol macro is used just like a variable
    @test eval_jil("(symbol-macrolet ((begin 1) (end 9)) (list begin end))") == list(1, 9)
    # Anywhere inside the scope
    @test eval_jil("(macrolet ((tuple (x) `(list 'mac ,x))) (let ((x 1)) (define (f y) (tuple y)) (list (tuple x) (f 2))))") ==
          list(list(:mac, 1), list(:mac, 2))
    @test eval_jil("(let ((tuple (lambda (x) (list 'mine x)))) (global (define (special-form-next x) (tuple x))) (special-form-next 4))") ==
          list(:mine, 4)
    # And the ones that Julia only accepts at toplevel do the same in local scopes
    @test eval_jil("(let ((export (lambda (x) (* 2 x)))) (define (type x) (* 3 x)) (list (export 4) (type 4)))") == list(8, 12)
    let mod = Core.eval(Here, :(module RedefinedForms using JiL; tuple(x) = (:julia, x); end))
      @test include_string(mod, "(begin (define (vect x) (* 2 x)) (def a (vect 4)))
                                 (def b (vect 5)) (def (= a b) 'eq) (def (values x) (list 'v x))
                                 (list a b (= 1 1) (values 1) (tuple 3) (map = '(1) '(2)))") ==
            list(8, 10, :eq, list(:v, 1), (:julia, 3), list(:eq))
    end
    # The macros of JiL do not use the definition of the user
    let mod = Core.eval(Here, :(module RedefinedVect using JiL; vect(x, y) = [x, y]; end))
      @test include_string(mod, "(defclass Shape () ((name :initform 1 :reader shape-name) size)) (defclass Round (Shape) (x))
                                 (list (shape-name (new Round)) (vect 1 2))") == list(1, [1, 2])
      @test include_string(mod, "(let ((vect 3)) (defclass Local () (a (b :initform 2))) (list vect (. (new Local) b)))") == list(3, 2)
    end
    @test eval_jil("(list (= 1 1) (values 1 2) (vect 3) (tuple 4))") == list(true, (1, 2), [3], (4,))
  end
  @testset "Forms that fail define nothing" begin
    let mod = Core.eval(Here, :(module FailedForms using JiL; end)),
        run(form) = include_string(mod, form)
      @test_throws "Unbound variable nowhere" run("(begin (macro m () 1) (define (when x) x) (set! nowhere 1))")
      @test isempty(JiL.find_JiL_scope(mod).lifted_forms)
      @test_throws "`m` not defined" run("(m)")
      @test run("(when true 5)") == 5
      @test_throws "Unbound variable nowhere" run("(let () (macro m () 1) (set! nowhere 1))")
      @test run("(+ 1 1)") == 2
      # Even when the macro was already used
      @test_throws "if requires 3 arguments" run("(begin (macro unless (x) x) (def (f y) (unless y)) (if))")
      @test run("(unless false 4)") == 4
      @test_throws "if requires 3 arguments" run("(let () (global (macro n () 5)) (n) (if))")
      @test_throws "`n` not defined" run("(n)")
      @test run("(let () (global (macro n () 5)) (n))") == 5
      @test_throws "if requires 3 arguments" run("(begin (macro n () 6) (def (f) (n)) (if))")
      @test run("(n)") == 5
      @test isempty(JiL.find_JiL_scope(mod).lifted_forms)
    end
  end
  @testset "Time to compile calls to many functions" begin
    # Each new name used to take about 17 ms
    let form(name) = list(name, 1, 2), convert(name) = JiL.tojulia(form(name), JiL.JiL_scope)
      convert(:warm_up)
      @test (@elapsed foreach(i -> convert(Symbol(:some_function_, i)), 1:200)) < 1
    end
  end
end

@testset "Source locations" begin
  # Quoted forms become plain runtime data: no Sourced wrappers survive.
  @test jilEval"'(1 2 3)" isa Cons
  @test jilEval"(car '((1 2) 3))" isa Cons

  # Methods defined in a .jil file know their file and line, stack traces
  # are attributed to the statement that failed, and forms spliced by a
  # macro keep their own location through the expansion.
  let dir = mktempdir(),
      path = joinpath(dir, "loctest.jil")
    Base.write(path, join([
      "#lang:jil",                                          # 1
      "",                                                   # 2
      "(def (loctest_inner x)",                             # 3
      "  (if (> x 0)",                                      # 4
      "    (error \"boom\")",                               # 5
      "    x))",                                            # 6
      "",                                                   # 7
      "(def (loctest_middle x)",                            # 8
      "  (loctest_inner (* x 2)))",                         # 9
      "",                                                   # 10
      "(macro loctest_when (condition (... actions))",      # 11
      "  (let ((actions (as-list actions)))",               # 12
      "    `(if ,condition (begin ,@actions) nothing)))",   # 13
      "",                                                   # 14
      "(def (loctest_user x)",                              # 15
      "  (loctest_when (> x 0)",                            # 16
      "    (error \"boom in macro body\")))",               # 17
      "",                                                   # 18
      "(def (loctest_lam x)",                               # 19
      "  ((lambda (v)",                                     # 20
      "     (error \"boom in lambda\")) x))",               # 21
      ""], "\n"))
    include(path)
    let inner = getglobal(Here, :loctest_inner),
        middle = getglobal(Here, :loctest_middle),
        user = getglobal(Here, :loctest_user),
        frames_of(f, args...) =
          try
            Base.invokelatest(f, args...)
            Base.StackTraces.StackFrame[]
          catch e
            stacktrace(catch_backtrace())
          end,
        frame(frames, name) = first(f for f in frames if f.func === name),
        # Since Julia 1.14, the code that comes from a macro has its own frames.
        line(frames, name) =
          let i = findfirst(f -> f.func === name, frames),
              from = findprev(f -> f.func !== Symbol("macro expansion"), frames, i - 1)
            frames[something(from, 0) + 1].line
          end
      @test basename(functionloc(inner)[1]) == "loctest.jil"
      @test functionloc(inner)[2] == 3
      @test functionloc(middle)[2] == 8
      @test functionloc(user)[2] == 15
      let frames = frames_of(middle, 3)
        @test basename(String(frame(frames, :loctest_inner).file)) == "loctest.jil"
        @test line(frames, :loctest_inner) == 5
        @test line(frames, :loctest_middle) == 9
      end
      let frames = frames_of(user, 1)
        @test line(frames, :loctest_user) == 17
      end
      # Anonymous functions are named after their context and source line.
      let lam = getglobal(Here, :loctest_lam),
          frames = frames_of(lam, 1)
        @test line(frames, Symbol("loctest_lam/lambda:20")) == 21
      end
      # Scrubbed JiL frames render their signatures as s-expressions.
      let frames = JiL.jil_scrub(frames_of(middle, 3))
        @test any(f -> String(f.func) == "(loctest_middle (:: x Int64))", frames)
      end
    end
  end
end

@testset "Internal definitions" begin
  # Each case has a global with the same name, which must be preserved
  let id_x_after(text) = eval_jil("(def id-x 100) (list $text id-x)")
    @testset "$text" for (text, value) in [
        # set! changes the variable of the internal definition
        "((lambda (xs) (define id-x 0) (for (x xs) (set! id-x (+ id-x x))) id-x) '(1 2 3))" => 6,
        "(let () (def id-x 0) (set! id-x 1) id-x)" => 1,
        "(let () (define-values (id-x y) (values 1 2)) (set! id-x 5) (+ id-x y))" => 7,
        "(let ((c true)) (if c (define id-x 3) (define id-x 4)) (set! id-x (+ id-x 1)) id-x)" => 4,
        "(let ((c true)) (when c (define id-x 3)) (set! id-x 5) id-x)" => 5,
        "(let ((c true)) (cond (c (define id-x 3)) (else 1)) (set! id-x 5) id-x)" => 5,
        "(let () (id-define id-x 3) (set! id-x 5) id-x)" => 5,
        "(let () (macrolet ((m () '(define id-x 3))) (m)) (set! id-x 5) id-x)" => 5,
        # even when the definition is after the function that contains the set!
        "(let () (define (inc) (set! id-x (+ id-x 1))) (define id-x 0) (inc) (inc) id-x)" => 2,
        "(let () (define (inc) (set! id-x (+ id-x 1))) (begin (define id-x 0) (inc)) id-x)" => 1,
        # or is only made in some cases
        "(let ((c true)) (set! id-x 1) (if c (define id-x (+ id-x 1)) 0) id-x)" => 2,
        "(let ((c true)) (set! id-x 1) (when c (define id-x 2)) id-x)" => 2,
        "(let ((c 1)) (set! id-x 1) (cond ((== c 1) (define id-x 2)) (else 0)) id-x)" => 2,
        "((lambda (c) (define id-x (begin (set! id-x 1) (+ id-x c)))) 2)" => 3,
        "(let () (try (define id-x (begin (set! id-x 1) (+ id-x 1))) e e))" => 2,
        # An internal definition does not change the variables around it
        "(let ((id-x 1)) (let () (def id-x 2) id-x) id-x)" => 1,
        "(let ((id-x 1)) (let ((y 2)) (define id-x y) (set! id-x 3)) id-x)" => 1,
        "(let ((id-x 1)) (def (f v) (begin (def id-x v) id-x)) (f 5) id-x)" => 1,
        "(let ((id-x 1)) (let loop ((i 0)) (define id-x i) (if (< i 3) (loop (+ i 1)) id-x)) id-x)" => 1,
        "(let ((id-x 1)) (for (i '(1 2)) (define id-x i)) id-x)" => 1,
        "(let ((id-x 1)) (let () (def (id-x) 2) (id-x)) id-x)" => 1,
        "(let ((id-x 1)) (try (def id-x 2) e e) id-x)" => 1,
        "(let loop ((i 0)) (if (== i 0) (begin (define loop 5) loop) (loop 0)))" => 5,
        "(let ((id-x 1)) (guard (id-x (else (define id-x 3) id-x)) (raise 2)) id-x)" => 1,
        "(let ((id-x 1)) (do ((i 0 (+ i 1))) ((== i 2) id-x) (define id-x i)))" => 1,
        "(let ((id-x 1)) (letrec ((f (lambda () id-x))) (define id-x 2) (f)))" => 1,
        "(let ((id-x 1)) (let* ((y (begin (def id-x 2) id-x))) (def id-x 3) y) id-x)" => 2,
        "(let ((id-x 1)) (let () (macro id-x () 5) (def id-x 3) id-x) id-x)" => 1,
        "(let ((id-x 1)) (let () (defgeneric id-x (a)) (defmethod id-x ((a Top)) a) (id-x 3)) id-x)" => 1,
        "(let () (define id-x 5) (define (f (kw z (begin (define id-x 1) id-x))) (define id-x z) id-x) (f) id-x)" => 5,
        # but redefines the ones in the same scope, including parameters
        "(let ((id-x 1)) (def id-x (+ id-x 1)) id-x)" => 2,
        "(let* ((id-x 1) (y 2)) (def id-x (+ id-x y)) id-x)" => 3,
        "((lambda (id-x y) (define id-x (+ id-x y)) id-x) 1 2)" => 3,
        "(let ((id-x 1)) (macrolet ((m () '(define id-x 2))) (m)) id-x)" => 2,
        "(let () (def (f (:: x Int)) 'int) (def (f (:: x String)) 'string) (f \"a\"))" => Symbol("string"),
        "((lambda (id-x y) (define-values (id-x y) (values y id-x)) (- id-x y)) 1 2)" => 1,
        "(let () (define-values (_ id-x) (values 1 2)) id-x)" => 2,
        # Local variables and globals can be assigned together
        "(let ((a 1)) (set! (a id-y) (values 3 4)) (+ a id-y))" => 7]
      eval_jil("(def id-y 0) (defmacro (id-define . args) `(define ,@args))")
      @test id_x_after(text) == list(value, 100)
    end
  end
  @testset "Macros" begin
    @test eval_jil("(let () (defmacro (id-m a) `(+ ,a 1)) (id-m 2))") == 3
    @test eval_jil("(define (id-f) (when true (defmacro (id-m2) '(define id-z 1)) (id-m2) (set! id-z 2) id-z)) (id-f)") == 2
    # Definitions inside macrolet and symbol-macrolet belong to the scope around them
    @test eval_jil("(macrolet ((k () 7)) (def id-k1 (k)) (define (id-k2) (+ (k) id-k1))) (list id-k1 (id-k2))") == list(7, 14)
    @test eval_jil("(symbol-macrolet ((k 7)) (define id-k3 k)) id-k3") == 7
    @test eval_jil("(begin (symbol-macro id-s 4) (list id-s))") == list(4)
  end
  @testset "Location of the errors" begin
    # The innermost macro call that fails, as in Julia
    let locations(e) = e isa LoadError ? [e.line, locations(e.error)...] : [],
        lines(text) = try
          include_string(Here, text)
        catch e
          locations(e)
        end
      @test last(lines("(define (id-e)\n  1\n  (when true\n    (when)))")) == 4
      @test last(lines("(define (id-e)\n  1\n  (when true\n    (set! id-nothing 1)))")) == 3
    end
  end
  @testset "Arguments of Julia macros" begin
    # Some macros create a scope
    @test eval_jil("(define (id-j1) (define v 10) (fetch (@async (begin (define v 1) (set! v 2)))) v) (id-j1)") == 10
    @test eval_jil("(def id-j2 0)
                    (define (id-j3) (@sync (define id-j2 5)) (@sync (set! id-j2 7)))
                    (id-j3)
                    id-j2") == 7
    # while others do not
    @test eval_jil("(define (id-j4) (@inbounds (begin (define v 3))) (set! v (+ v 1)) v) (id-j4)") == 4
    # and there are the ones that go to the module
    @test eval_jil("(define (id-j5) (@eval (begin (define (id-j6) 5) (define id-j7 6)))) (id-j5) (list (id-j6) id-j7)") == list(5, 6)
    @test eval_jil("(let () (@inbounds (global (def id-j8 1))) 2) id-j8") == 1
  end
  @testset "Arguments of @eval" begin
    let mod = Core.eval(Here, :(module EvalsJiL
                                  using JiL
                                  module Other; export y; x = 1; end
                                  using .Other
                                  x = 10
                                end)),
        eval_in_mod(text) = include_string(mod, text)
      # The assignments and the definitions are done in the module of the @eval
      @test eval_in_mod("(@eval Other (set! x 5)) (list x (. Other x))") == list(10, 5)
      @test eval_in_mod("(define (f) (@eval Other (set! x 6))) (f) (list x (. Other x))") == list(10, 6)
      @test eval_in_mod("(@eval Other (def (g v) (set! x v))) ((. Other g) 7) (list x (. Other x))") == list(10, 7)
      @test eval_in_mod("(let ((z 1)) (@eval Other (def k (begin (set! x 8) x)))) (list x (. Other x))") == list(10, 8)
      @test eval_in_mod("(@eval (set! x 11)) (list x (. Other x))") == list(11, 8)
      @test eval_in_mod("(@eval Other (def y 3)) y") == 3
      @test eval_in_mod("(@eval (define-values (a b) (values 1 2))) (list a b)") == list(1, 2)
      @test eval_in_mod("(try (@time (define-values (c d) (values 1 2))) e e) (list c d)") == list(1, 2)
      @test eval_in_mod("(@eval (global q)) (@isdefined q)") == false
    end
  end
  @testset "Definitions at toplevel" begin
    @test eval_jil("(begin (define id-t1 0) (set! id-t1 5)) id-t1") == 5
    @test eval_jil("(try (def id-t2 1) e e) id-t2") == 1
    @test eval_jil("(try (begin (define (id-t3 x) (* 2 x)) (defconst id-t4 3)) e e) (id-t3 id-t4)") == 6
    @test eval_jil("(def id-t6 1) (def id-t7 2) (define-values (id-t6 id-t7) (values id-t7 id-t6)) (list id-t6 id-t7)") == list(2, 1)
    @test eval_jil("(try (begin (defgeneric id-t8 (s)) (defmethod id-t8 ((s Top)) 3)) e e) (id-t8 1)") == 3
    @test eval_jil("(let () (global (defconst id-t9 4)) id-t9) id-t9") == 4
    @test eval_jil("(let () (global (defmacro (id-t10 x) `(+ ,x 1))) (id-t10 3))") == 4
    @test eval_jil("(let () (global (def id-t5 1)) (def id-t5 2) (set! id-t5 (+ id-t5 1))) id-t5") == 3
  end
  @testset "Efficiency" begin
    @test Base.return_types(eval_jil("(define (id-r) (define a 1) (define b (+ a 1)) (* b 10)) id-r")) == [Int]
    # Nested functions with the same generated name do not capture themselves
    @test fieldtypes(typeof(eval_jil("(when true (lambda (x) (when true (lambda (y) (+ x y)))))"))) == ()
  end
end

@testset "Assignment as an expression" begin
  for (text, value) in [
      "(let ((r (set! X 2))) (list r X))" => list(2, 2),
      "(let ((a 1) (r (set! X 2))) (list a r X))" => list(1, 2, 2),
      "(values (set! X 2) X)" => (2, 2),
      "(tuple (set! X 2) X)" => (2, 2),
      "(vect (set! X 2) X)" => [2, 2],
      "(case (set! X 2) ((2) 'two) (else X))" => :two,
      "(let-values (((a b) (values (set! X 2) 3))) (list a b X))" => list(2, 3, 2),
      "(do ((i 0 (+ i 1)) (s 0 (set! X (+ X 1)))) ((== i 2) (list s X)))" => list(3, 3)]
    @test eval_jil("(def as-g 1) " * replace(text, "X" => "as-g")) == value
    @test eval_jil("(let ((as-l 1)) $(replace(text, "X" => "as-l")))") == value
  end
end

@testset "Assignment of variables from Julia" begin
  let mod = Core.eval(Here, :(module AssignsJulia
                                using JiL
                                x = 1
                                global y::Int
                                module Other; export z, w; z = 1; w = 1; end
                                using .Other: z
                                using .Other
                              end))
    @test include_string(mod, "(set! x 2)\n(def (set-x! v) (set! x v))\n(set-x! (+ x 1))\nx") == 3
    @test include_string(mod, "(set! y 2)\ny") == 2
    # The variables of other modules cannot be assigned, just like in Julia
    @test_throws Exception include_string(mod, "(set! z 2)")
    @test occursin("Unbound variable w", sprint(showerror, error_of(() -> include_string(mod, "(set! w 2)"))))
    @test occursin("Unbound variable nothing-here",
                   sprint(showerror, error_of(() -> include_string(mod, "(set! nothing-here 2)"))))
    @test (mod.Other.z, mod.Other.w) == (1, 1)
  end
end

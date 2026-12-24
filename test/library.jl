include("helpers.jl")
using LinearAlgebra: LinearAlgebra
using Random: Xoshiro

@testset "Library" begin
  @testset "Equivalence" begin
    for text in ["(equal? '(1 2) (cdr '(a 1 2)))",
                 "(equal? '() (cdr '(a)))",
                 "(eqv? '() (cdr '(a)))",
                 "(pair? (member '(1 2) (list (cdr '(a 1 2)))))",
                 "(eqv? +nan.0 +nan.0)",
                 "(eqv? missing missing)",
                 "(equal? (make-vector 2 7) (vector 7 7))",
                 "(equal? (vector '(1 2)) (vector (cdr '(a 1 2))))",
                 "(equal? (vector (list missing)) (vector (list missing)))"]
      @test eval_jil(text) === true
    end
    for text in ["(eqv? 0.0 -0.0)", "(eqv? 2 2.0)", "(equal? 2 2.0)", "(equal? '(1) '(1.0))",
                 "(equal? '(1 a) '(1.0 a))", "(equal? '(0.0) '(-0.0))",
                 "(equal? (julia \"Any[1]\") (julia \"Any[1.0]\"))",
                 "(equal? (vector 1 2) (vector 1))", "(equal? \"a\" 'a)", "(equal? '(1) (vector 1))"]
      @test eval_jil(text) === false
    end
    @test JiL.var"equal?"("abc", SubString("xabc", 2, 4))
  end
  @testset "Parameters have identity" begin
    @test eval_jil("(define param-a (make-parameter 10))
                    (define param-b (make-parameter 10))
                    (parameterize ((param-a 2)) (list (param-a) (param-b)))") == list(2, 10)
    @test eval_jil("(list (param-a) (param-b))") == list(10, 10)
  end
  @testset "cond and case" begin
    @test eval_jil("(cond ((string->number \"0\") => list) (else 'no))") == list(0)
    @test eval_jil("(cond (0.0) (else 'no))") === 0.0
    @test eval_jil("(cond (missing) (else 'no))") === missing
    @test eval_jil("(cond (false) (else 'no))") == :no
    @test eval_jil("(case 2 ((1 2) => (lambda (x) (list 'got x))) (else 'no))") == list(:got, 2)
    @test eval_jil("(case 5 ((1 2) 'no) (else => (lambda (x) (list 'got x))))") == list(:got, 5)
    @test eval_jil("(case 1 ((1 2)) (else 'no))") == true
    @test eval_jil("(case 5 ((1 2) 'a) ((3)) (else 'no))") == :no
  end
  @testset "guard" begin
    @test error_of(() -> eval_jil("(guard (e ((string? e) 'str)) (sqrt -1.0))")) isa DomainError
    @test eval_jil("(guard (outer (true (list 'outer outer)))
                      (guard (inner ((string? inner) inner)) (raise 42)))") == list(:outer, 42)
    @test eval_jil("(guard (e ((string? e) e)) (raise \"a\"))") == "a"
    @test eval_jil("(guard (e (else 'handled)) (raise 1))") == :handled
    @test eval_jil("(guard (e (else 'handled)) 1 2)") == 2
  end
  @testset "Parameters" begin
    let run(text) = eval_jil("(let ((p (make-parameter 1)) (q (make-parameter 2 (lambda (x) (* 10 x))))) $text)")
      # The converter is applied to all values
      @test run("(list (q) (parameterize ((q 3)) (q)) (q))") == list(20, 30, 20)
      # The values can have any type
      @test run("(parameterize ((p \"a\")) (p))") == "a"
      # The values are computed before the parameters change
      @test run("(parameterize ((p 5) (q (p))) (list (p) (q)))") == list(5, 10)
      # The tasks started inside see the same values, and other tasks do not
      @test run("(parameterize ((p 5)) (list (fetch (@async (p))) (fetch (schedule (@task (p))))))") == list(5, 5)
      @test run("(let ((t (@task (p)))) (parameterize ((p 5)) (p)) (schedule t) (fetch t))") == 1
      # Changing the current value
      @test run("(begin (q 4) (list (parameterize ((q 5)) (q 6) (q)) (q)))") == list(60, 40)
      # The previous values are restored after errors
      @test run("(list (guard (e (true e)) (parameterize ((p 5)) (raise (p)))) (p))") == list(5, 1)
      @test run("(parameterize () (define x (p)) (+ x 1))") == 2
    end
    @test_throws "invalid radix" eval_jil("""(let ((radix (make-parameter 10 (lambda (x) (if (<= 2 x 16) x (error "invalid radix"))))))
                                               (parameterize ((radix 0)) (radix)))""")
    @test JiL.with(() -> 1) == 1
    # The parameters of other packages, where p() is the current value and p(value) changes it
    let value = Ref{Any}(1), foreign = (args...) -> isempty(args) ? value[] : (value[] = only(args)), p = JiL.Parameter(2, x -> 10x)
      @test JiL.with(() -> (foreign(), p()), foreign, 3, p, foreign()) == (3, 10)
      @test_throws "wrong" JiL.with(() -> error("wrong"), p, 5, foreign, 4)
      @test (foreign(), p()) == (1, 20)
    end
    # The value of a parameter with a type is known by the compiler
    let p = JiL.Parameter{Int}(1)
      @test @inferred(p()) == 1 && @inferred(JiL.with(p, p, 2)) == 2
      @test_throws MethodError p("a")
    end
  end
  @testset "Numbers and strings" begin
    let to_number = eval_jil("string->number"), to_string = eval_jil("number->string")
      for text in ["abc", "", " 1", "1 ", "nan", "Inf", "0x10", "1e400", "0/0", "1/", "/2", "1/-2", "+", "-", ".", "true", "é", "#xfg", "#", "1_0"]
        @test to_number(text) === false
      end
      for (text, value) in Pair{String,Any}["12" => 12, "1/2" => 1//2, "-4/2" => -2, "1.5" => 1.5, "1e2" => 100.0, "1.5f0" => 1.5f0, "+inf.0" => Inf,
                            "-inf.0" => -Inf, "+nan.0" => NaN, "#xff" => 255, "#e1.5" => 3//2]
        @test to_number(text) === value
      end
      @test to_number("123456789012345678901234567890") == 123456789012345678901234567890
      @test to_number(SubString("a12", 2)) === 12
      for (text, base, value) in [("12", 2, false), ("101", 2, 5), ("ff", 16, 255), ("1/11", 2, 1//3), ("1.5", 2, false), ("zz", 36, 1295), ("z", 35, false)]
        @test to_number(text, base) === value
      end
      # All numbers can be read again
      let rng = Xoshiro(1),
          numbers = Any[rand(rng, Int, 20); rand(rng, Int128, 5); big(rand(rng, Int128))^2; rand(rng, -9:9, 20) .// rand(rng, 1:9, 20);
                        randn(rng, 20); randn(rng, 5) .* 1e300; randn(rng, 5) .* 1e-310; randn(rng, Float32, 5); Inf; -Inf; NaN; -0.0; 1.0f10]
        for n in numbers
          @test isequal(to_number(to_string(n)), n)
          n isa Union{Integer, Rational} && @test all(base -> to_number(to_string(n, base), base) == n, (2, 8, 16, 36))
        end
        @test typeof(to_number(to_string(1.5f0))) == Float32
      end
      @test to_string(4//2) == "2" && to_string(1//2) == "1/2" && to_string(-5//3, 2) == "-101/11"
      @test_throws "radix 2" to_string(1.5, 2)
      @test_throws MethodError to_string("a")
    end
    @test eval_jil("(map exact (list 2.0 2.5 1/2 7 1e30 -1e19))") == list(2, 5//2, 1//2, 7, big(1e30), -big(10)^19)
    @test eval_jil("(exact 2.0)") === 2 && eval_jil("(exact (complex 2 0))") === 2
    @test eval_jil("(= (exact 0.1) #e0.1)") == false && eval_jil("(exact 0.1)") == big(0.1)
    @test_throws "Inf does not have an exact value" eval_jil("(exact +inf.0)")
    @test_throws "NaN does not have an exact value" eval_jil("(exact +nan.0)")
    @test eval_jil("(map (lambda (f) (map f '(1 1.0 1.5 3/2 +inf.0 +nan.0 a \"b\" ()))) (list number? real? rational? integer?))") ==
          list(list(true, true, true, true, true, true, false, false, false),
               list(true, true, true, true, true, true, false, false, false),
               list(true, true, true, true, false, false, false, false, false),
               list(true, true, false, false, false, false, false, false, false))
    # Booleans are not numbers
    @test eval_jil("(filter number? (map string->number '(\"10\" \"n/a\" \"20\")))") == list(10, 20)
    @test eval_jil("(map (lambda (f) (f true)) (list number? complex? real? rational? integer? exact? exact-integer? inexact? boolean?))") ==
          list(false, false, false, false, false, false, false, false, true)
    # The results are integers of the same kind as the argument
    @test eval_jil("(list (floor -7/2) (ceiling -7/2) (truncate -7/2) (round -7/2) (round 5/2))") == list(-4, -3, -3, -4, 2)
    @test eval_jil("(floor (big 1e30))") == big(1e30) && eval_jil("(ceiling 100000000000000000000)") == big(10)^20
    @test_throws "InexactError" eval_jil("(floor 1e30)")
  end
  @testset "Tolerance of rationalize" begin
    @test eval_jil("(list (rationalize 0.3 1/10) (rationalize 0.3 0.1) (rationalize 0.5))") == list(1//3, 1//3, 1//2)
    @test eval_jil("(rationalize (complex 0.5 0.3) 0.1)") == 1//2 + 1//3*im
    @test eval_jil("(rationalize Int32 0.5)") === Int32(1)//Int32(2)
    # The function in Base does not change.
    @test_throws MethodError Base.rationalize(0.3, 1//10)
    @test all(m -> m.module !== JiL, methods(Base.rationalize))
  end
  @testset "Comparisons with any number of arguments" begin
    let rng = Xoshiro(2), ops = ["=" => ==, "<" => <, ">" => >, "<=" => <=, ">=" => >=]
      for (name, op) in ops, n in 2:6, _ in 1:10
        let xs = rand(rng, Any[1, 2, 3, 2.0, 5//2], n), xs = rand(rng, Bool) ? sort(xs, rev=rand(rng, Bool)) : xs,
            expected = all(op(xs[i], xs[i+1]) for i in 1:n-1), text = join(map(JiL.decimal_text, map(x -> x isa Rational ? 2.5 : x, xs)), " ")
          @test eval_jil("(list ($name $text) (apply $name '($text)) ($name (... '($text))) (apply (if true $name +) '($text)))") ==
                list(expected, expected, expected, expected)
        end
      end
    end
    @test eval_jil("(list (string=? \"a\" \"a\" \"a\") (string=? \"a\" \"a\" \"b\") (string-ci=? \"a\" \"A\" \"a\") (string-ci=? \"a\" \"A\" \"b\"))") ==
          list(true, false, true, false)
    # With less than two arguments
    @test eval_jil("(map (lambda (op) (list (apply op '()) (apply op '(1)))) (list < > <= >= =))") == list(fill(list(true, true), 5)...)
    @test eval_jil("(list (<) (=) (< (... '(1))) (= (... '())) (string=?) (string=? \"a\") (string-ci=? \"a\"))") == list(fill(true, 7)...)
    @test eval_jil("(list (filter (< 3) '(1 2 3 4)) (filter (= 3) '(1 2 3 4)))") == list(list(1, 2), list(3))
    # The values are the functions of Julia, which might have methods for their types
    @test eval_jil("(list < > <= >=)") == list(<, >, <=, >=)
    @test eval_jil("(map < (julia \"[1, 3]\") (julia \"[2, 2]\"))") == [true, false]
    # All arguments are evaluated
    @test eval_jil("(let ((n 0)) (< 2 1 (begin (set! n 1) 3)) n)") == 1
    # The ones of the user
    @test eval_jil("(let ((< (lambda xs (length xs)))) (list (< 1 2) (< 1 2 3)))") == list(2, 3)
    let mod = Core.eval(Here, :(module OwnComparison using JiL; struct Size n end; Base.isless(a::Size, b::Size) = a.n < b.n; >(xs...) = length(xs); end))
      @test include_string(mod, "(list (< (Size 1) (Size 2) (Size 3)) (> 1 2) (> 1 2 3))") == list(true, 2, 3)
    end
    # Julia code is not affected
    @test_throws MethodError (<=)(1, 2, 3)
    @test eval_jil("(@macroexpand (< 1 2))") == :(1 < 2)
    @test eval_jil("(string <)") == "<" && eval_jil("(eq? < <)")
    @test eval_jil("(apply < '(1 2))") && eval_jil("(sort (vector 2 3 1) (kw lt >))") == [3, 2, 1]
    @test Base.invokelatest(eval_jil("(lambda (l) (apply < l))"), list(1:20_000...))
    let f = eval_jil("(def (between x) (< 0 x 1.5)) between")
      @test Base.return_types(f, (Int,)) == [Bool]
      allocated(f, x) = @allocated f(x)
      Base.invokelatest(allocated, f, 1)
      @test Base.invokelatest(allocated, f, 1) == 0
    end
  end
  @testset "Vectors" begin
    let same(v1, v2) = length(v1) == length(v2) && all(map(===, v1, v2))
      for (text, elts) in Pair{String,Any}["true 2" => Any[true, 2], "1 2.5 1/2" => Any[1, 2.5, 1//2], "1 2" => [1, 2], "a \"b\" #\\c" => Any[:a, "b", 'c'], "" => []]
        for text in ["(list->vector '($text))", "'#($text)", "#($text)", "(vector-ref '#(#($text)) 0)", "`#($text)",
                     "(vector $(replace(text, "a" => "'a")))"]
          @test same(eval_jil(text), elts)
        end
      end
    end
    @test eval_jil("(list (vector 1 2) #(1 2) (list->vector '(1 2)))") == list([1, 2], [1, 2], [1, 2])
    @test eval_jil("(map typeof (list (vector 1 2) #(1 2) (list->vector '(1 2)) #()))") == list(Vector{Int}, Vector{Int}, Vector{Int}, Vector{Any})
    @test eval_jil("(push! (vector) 1)") == [1]
    # Unquote inside nested vectors
    @test eval_jil("(let ((x 5) (y '(6 7))) (list `#(1 #(2 ,x)) `(a #(,x ,@y) #()) `#((a ,x) #(#(,@y)))))") ==
          list([1, [2, 5]], list(:a, [5, 6, 7], []), [list(:a, 5), [[6, 7]]])
    @test eval_jil("(begin (macro unassigned () (make-vector 2)) (length (unassigned)))") == 2
    # The forms inside vectors do not have locations
    for text in ["'#((a b))", "#((a b))", "(car '(#((a b))))", "'#(#((a b)))"]
      @test !occursin("Sourced", string(typeof(eval_jil(text)))) && !(first(eval_jil(text)) isa JiL.Sourced)
    end
    @test eval_jil("(let ((v (vector 1 2 3 4 5))) (list (vector-fill! (vector-copy v) 0) (vector-fill! (vector-copy v) 0 3) (vector-fill! (vector-copy v) 0 1 3)))") ==
          list([0, 0, 0, 0, 0], [1, 2, 3, 0, 0], [1, 0, 0, 4, 5])
    @test eval_jil("(let ((v (vector 1 2 3 4 5)) (w (vector 9 8 7)))
                      (list (vector-copy! (vector-copy v) 0 w) (vector-copy! (vector-copy v) 3 w 1) (vector-copy! (vector-copy v) 1 w 0 1) (vector-copy! v 1 v 0 3)))") ==
          list([9, 8, 7, 4, 5], [1, 2, 3, 8, 7], [1, 9, 3, 4, 5], [1, 1, 2, 3, 5])
    @test_throws "BoundsError" eval_jil("(vector-copy! (vector 1) 0 (vector 1 2))")
    @test eval_jil("(list (string->vector \"ação\") (string->vector \"ação\" 2) (string->vector \"ação\" 1 3))") ==
          list(['a', 'ç', 'ã', 'o'], ['ã', 'o'], ['ç', 'ã'])
    @test eval_jil("(map bytevector? (list (julia \"UInt8[1]\") (vector 1) 1))") == list(true, false, false)
  end
  @testset "Lists" begin
    # Any callable object can be used
    struct Adder n end
    (a::Adder)(xs...) = a.n + sum(xs)
    @test map(Adder(1), list(1, 2)) == list(2, 3)
    @test map(Adder(1), (list(1, 2) for _ in 1:6)...) == list(7, 13)
    @test map(tuple, list(1, 2), list(3, 4, 5), list(6, 7)) == list((1, 3, 6), (2, 4, 7))
    @test eval_jil("(begin (defgeneric mapped (x)) (defmethod mapped (x) (list x)) (map mapped '(1 2)))") == list(list(1), list(2))
    @test eval_jil("(let ((p (make-parameter true))) (map (lambda (l) (length l)) (list (map (lambda (x) (p)) '(1 2)))))") == list(2)
    @test filter(Base.Fix2(>, 1), list(1, 2, 3)) == list(2, 3)
    @test list(1, 2, 3)[end] == 3 && collect(Iterators.drop(list(1, 2, 3), 1)) == [2, 3]
  end
  @testset "Printing" begin
    let output(text) = mktemp() do path, io
          redirect_stdout(() -> eval_jil(text), io)
          close(io)
          read(path, String)
        end
      @test output("(write (list \"a\\\"b\\n\\\\\" #\\a #\\space 'c '#{d e}# '#{1}# (vector 1 \"f\") '(1 2 . \"g\") 1/2 '()))") ==
            raw"""("a\\\"b\n\\\\" #\a #\space c #{d e}# #{1}# #(1 "f") (1 2 . "g") 1/2 ())"""
      @test output("(display (list \"a\\\"b\" #\\a 'c (vector 1 \"f\") '(1 2 . \"g\") '()))") == "(a\"b a c #(1 f) (1 2 . g) ())"
      # Everything that is written can be read again
      let rng = Xoshiro(3),
          chars = ['a', 'Z', '1', ' ', '"', '\\', '\n', '\t', '\0', '\x7f', '$', 'ã', '€', '😀', '(', ')', ';', '#', '\'', '|', '.', '\u200b'],
          text() = String(rand(rng, chars, rand(rng, 0:6))),
          atoms = [() -> rand(rng, -99:99), () -> randn(rng), () -> rand(rng, 1:6)//7, text, () -> rand(rng, chars), () -> Symbol(replace(text(), '\0' => "")),
                   () -> rand(rng, Bool), () -> rand(rng, [:a, :+, Symbol("1+"), Symbol("..."), Symbol("true"), Symbol("+inf.0"), Symbol("."), Inf])],
          datum(depth) =
            depth == 0 || rand(rng) < 0.4 ? rand(rng, atoms)() :
            let elts = [datum(depth - 1) for _ in 1:rand(rng, 0:3)]
              rand(rng) < 0.3 ? JiL.vector_from(elts) :
              rand(rng) < 0.7 ? list(elts...) :
              foldr(cons, elts, init=rand(rng, -9:9))
            end,
          data = [datum(3) for _ in 1:300]
        Core.eval(Here, :(written_data = $(JiL.prepend(data, nil))))
        let read_data = eval_jil("'" * output("(write written_data)"))
          @test all(map(eval_jil("equal?"), read_data, JiL.prepend(data, nil)))
        end
      end
      # Values without syntax in JiL
      @test output("(begin (define v (make-vector 3)) (vector-set! v 0 1) (write (list v)) (display (make-vector 1)))") == "(#(1 #undef #undef))#(#undef)"
      @test output("(write (list (julia \"0x10\") (julia \"UInt8[1, 2]\") true))") == "(16 #(1 2) true)"
      @test output("(write (string->vector \"a\\xff\"))") == "#(#\\a #\\\xff)"
      # A macro might add elements to its arguments
      @test output("(begin (macro printed (x) (begin (write (cons 'a x)) (display `(b . ,x)) (print (list* 'c x)) 1)) (printed (1 (2))))") ==
            "(a 1 (2))(b 1 (2))(c 1 (2))"
      # Lists use the methods of the user
      @test output("(begin (struct Shown x) (module-def JiL (display (:: s (. (. Main $(nameof(Here))) Shown))) (print \"<\" (. s x) \">\")) (display (list (Shown 1) (vector (Shown 2)))))") ==
            "(<1> #(<2>))"
      @test length(output("(display (list->vector (map (lambda (x) 1) (list (... (make-vector 200000 0))))))")) == 400_002
    end
    @test string(cons("a", 'b')) == "(\"a\" . 'b')" && string(cons(:a, cons(1, :b))) == "(a 1 . b)"
    @test string(list("a", 'b', :c, cons("d", 1), nil)) == "(\"a\" 'b' c (\"d\" . 1) ())"
  end
  @testset "Exported names" begin
    @test filter(name -> !isdefined(JiL, name), names(JiL)) == []
    @test filter(name -> !isconst(JiL, name), names(JiL)) == []
  end
end

@testset "Error objects" begin
  @test jilEval"""(guard (e ((error-object? e)
                             (list (error-object-message e) (error-object-irritants e))))
                    (raise (JiLError "bad" (list 1 2))))""" == jilEval"""'("bad" (1 2))"""
  @test jilEval"""(guard (e ((error-object? e) (error-object-message e)))
                    (car (list)))""" == "head applied to an empty list"
  @test sprint(showerror, JiLError("no such color", list(42, :red))) == "no such color 42 'red"
  # MethodErrors involving JiL data are restated in JiL syntax.
  @test occursin("In JiL syntax, the failed call was (+ (1 2) 3).",
                 sprint(showerror, MethodError(+, (list(1, 2), 3))))
end

@testset "Names shared with Base" begin
  @testset "Exports" begin
    @test all(n -> getglobal(JiL, n) === getglobal(Base, n),
              filter(n -> Base.isexported(Base, n), names(JiL)))
    @test isempty(intersect(names(JiL), names(LinearAlgebra)))
  end
  @testset "Julia code uses Base" begin
    @test floor(2.7) === 2.0
    @test round(2.567, digits=2) === 2.57
    @test collect(values(Dict(1 => 2))) == [2]
    @test sprint(io -> write(io, "a")) == "a"
    @test sprint(io -> display(TextDisplay(io), 1)) == "1\n"
    let io = IOBuffer()
      write(io, "abc")
      truncate(io, 1)
      @test String(take!(io)) == "a"
    end
  end
  @testset "JiL code uses JiL" begin
    @test eval_jil("(list (floor -4.3) (round 7/2) (truncate -4.3))") === eval_jil("(list -5 4 -4)")
    @test eval_jil("(map floor '(1.5 2.5))") == list(1, 2)
    @test eval_jil("(apply values '(1 2))") == (1, 2)
    let output(text) = mktemp() do path, io
          redirect_stdout(() -> eval_jil(text), io)
          close(io)
          read(path, String)
        end
      @test output("(write \"a\")") == "\"a\""
      @test output("(write #\\a)") == "#\\a"
      @test output("(display \"a\")") == "a"
    end
    # The other uses are Julia's
    @test eval_jil("(round 2.567 (kw digits 2))") === 2.57
    @test eval_jil("(floor Int8 2.5)") === Int8(2)
    @test eval_jil("(let ((io (IOBuffer))) (write io \"abc\") (truncate io 1) (String (take! io)))") == "a"
  end
  @testset "Definitions of the user" begin
    for (text, value) in ["(let ((round 3)) round)" => 3,
                          "(let ((floor (lambda (x) 'mine))) (floor 1))" => :mine,
                          "((lambda (write) write) 5)" => 5,
                          "((lambda ((:: display Int)) display) 5)" => 5,
                          "((lambda ((kw display 1)) display))" => 1,
                          "((lambda ((... values)) values) 1 2)" => (1, 2),
                          "((lambda ((parameters (kw round 1)) x) (+ x round)) 1 (kw round 5))" => 6,
                          "(let loop ((write 1)) (if (> write 3) write (loop (+ write 1))))" => 4,
                          "(try (error \"a\") display (typeof display))" => ErrorException,
                          "(let () (define (floor x) (* x 10)) (floor 1))" => 10,
                          "(let () (def (floor x) (* x 10)) (floor 1))" => 10,
                          "(let () (define-values (round write) (values 1 2)) (+ round write))" => 3,
                          # Definitions that are only known after expanding macros
                          "(let ((c true)) (when c (define truncate 3)) truncate)" => 3,
                          "(let ((x 1)) (cond ((> x 1) (define write 1)) (else (define write 2))) write)" => 2,
                          "(macrolet ((m () '(define round 5))) (m) round)" => 5]
      @test eval_jil(text) == value
    end
    let eval_in(mod, text) = include_string(mod, "#lang:jil\n" * text, "none"),
        new_module(code="") =
          let mod = Core.eval(Here, :(module $(gensym(:Shared)) using JiL end))
            include_string(mod, code)
            mod
          end
      # Defined in JiL, also in the same form and with mutual recursion
      @test eval_in(new_module(), "(def (floor x) (* x 10)) (floor 1)") == 10
      @test eval_in(new_module(), "(begin (define (floor x) (* x 10)) (floor 1))") == 10
      @test eval_in(new_module(), "(define (floor x) (if (> x 5) x (floor (* x 10)))) (floor 1)") == 10
      # Defined or imported in Julia
      @test eval_in(new_module("floor(x) = 10x"), "(floor 1)") == 10
      @test eval_in(new_module("module A; export floor; floor(x) = 10x; end; using .A: floor"), "(floor 1)") == 10
      # When it is ambiguous, Julia explains the problem
      @test error_of(() -> eval_in(new_module("module A; export floor; floor(x) = 10x; end; using .A"), "(floor 1)")) isa
            UndefVarError
      # With recursion
      for form in ("def", "define", "defconst")
        @test eval_in(new_module(), "($form floor (lambda (x) (if (> x 5) x (floor (* x 10))))) (floor 1)") == 10
      end
      # By a macro of the user
      @test eval_in(new_module(), "(defmacro (my-define s b) `(define ,s ,b))
                                   (begin (my-define (write x) (* x 10)) (write 4))") == 40
      # In the same form
      for (form, value) in ["(struct round x) (. (round 7) x)" => 7,
                            "(mutable-struct floor a) (. (floor 3) a)" => 3,
                            "(defgeneric display (x)) (defmethod display (x) 'shown) (display 1)" => :shown,
                            "(defclass truncate () ()) (class-name truncate)" => :truncate,
                            "(defclass P () ((a :initform 1 :reader round))) (round (new P))" => 1]
        @test eval_in(new_module(), "(begin $form)") == value
      end
      # Even when the value is the function from Base
      @test eval_in(new_module(), "(def round (. Base round)) (round 2.7)") === 3.0
      @test eval_in(new_module("const floor = Base.floor"), "(floor 2.7)") === 2.0
      # Methods for the types of the user, added to the function from Base or from JiL
      @test eval_in(new_module("struct Money end; Base.round(::Money) = :money"), "(round (Money))") == :money
      @test eval_in(new_module("struct Money end"),
                    "(module-def JiL (display (:: m Money)) 'money) (display (Money))") == :money
      # A definition that fails has no effect
      let mod = new_module()
        @test_throws Exception eval_in(mod, "(define (floor x) (if))")
        @test eval_in(mod, "(floor 2.5)") === 2
      end
      # Previous uses see the new definition, as with any other name
      for definition in ("(define (floor x) (* x 10))", "floor(x) = 10x")
        let mod = new_module()
          @test eval_in(mod, "(define (f x) (floor x)) (f 1.5)") === 1
          include_string(mod, definition)
          @test eval_in(mod, "(f 1.5)") === 15.0
        end
      end
    end
  end
  @testset "Julia macros" begin
    @test eval_jil("(@isdefined floor)")
    @test eval_jil("(@something nothing (floor 2.5))") === 2
    @test eval_jil("(module SharedEnums (@enum Operation round other) (def x (string round))) (. SharedEnums x)") == "round"
    @test eval_jil("(module SharedEnumBlock (@enum Operation (begin round other)) (def x (string round))) (. SharedEnumBlock x)") == "round"
  end
  @testset "Efficiency" begin
    let f = eval_jil("(def (shared-floor x) (floor x)) shared-floor")
      @test Base.return_types(f, (Float64,)) == [Int]
    end
  end
  @testset "Generic functions" begin
    @test eval_jil("(module SharedGenerics
                      (defclass Shown () ((round :initform (round 2.7) :reader truncate)))
                      (defmethod display ((x Shown)) 'shown)
                      (defgeneric write (x))
                      (defmethod write ((x Shown)) 'written)
                      (def s (new Shown))
                      (def results (list (display s) (write s) (truncate s) (slot_ref s 'round))))
                    (. SharedGenerics results)") == list(:shown, :written, 3, 3)
  end
end

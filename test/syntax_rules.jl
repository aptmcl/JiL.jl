include("helpers.jl")

# The value of the forms after the definition of the macros used in several tests
with_macros(text) = eval_jil("""
  (let ()
    (define-syntax swap! (syntax-rules () [(_ a b) (let ((temp a)) (set! a b) (set! b temp))]))
    (define-syntax my-or
      (syntax-rules ()
        [(_) false]
        [(_ test) test]
        ;; As in Julia, a condition must be a Bool
        [(_ test rest ...) (let ((result test)) (if (eq? result false) (my-or rest ...) result))]))
    (define-syntax while
      (syntax-rules () [(_ test body ...) (let loop () (when test body ... (loop)))]))
    $text)""")

# The value of the macro call when the macro m has only that rule
with_rule(pattern, template, call) =
  eval_jil("(let-syntax ((m (syntax-rules () ($pattern $template)))) $call)")

@testset "Syntax rules" begin
  @testset "Patterns and templates" begin
    for (pattern, template, call, expected) in [
        ("(_ a)", "'a", "(m (x y))", "(x y)"),
        ("(_ a . r)", "'(a r)", "(m 1)", "(1 ())"),
        ("(_ a . r)", "'(a r)", "(m 1 2 3)", "(1 (2 3))"),
        ("(_ (a . b))", "'(b a)", "(m (1 . 2))", "(2 1)"),
        ("(_ a ...)", "'(a ... end)", "(m 1 2)", "(1 2 end)"),
        ("(_ a ... b c)", "'(c b (a ...))", "(m 1 2)", "(2 1 ())"),
        ("(_ a ... b c)", "'(c b (a ...))", "(m 1 2 3 4)", "(4 3 (1 2))"),
        ("(_ (a ... b . c))", "'((a ...) b c)", "(m (1 2 . 3))", "((1) 2 3)"),
        ("(_ (a b ...) ...)", "'((b ... a) ...)", "(m (1 2 3) (4) (5 6))", "((2 3 1) (4) (6 5))"),
        ("(_ (a b ...) ...)", "'(a ... b ... ...)", "(m (1 2 3) (4) (5 6))", "(1 4 5 2 3 6)"),
        ("(_ a (b ...))", "'((a b) ...)", "(m 1 (2 3))", "((1 2) (1 3))"),
        ("(_ (a ...) (b ...))", "'((a b) ...)", "(m (1 2) (3 4))", "((1 3) (2 4))"),
        # The variables that are inside more ellipses than in the pattern (the first one is from SRFI 149)
        ("(_ (a b ...) ...)", "'(((a b) ...) ...)", "(m (bar 1 2) (baz 3 4))", "(((bar 1) (bar 2)) ((baz 3) (baz 4)))"),
        ("(_ (a b ...) ...)", "'((a (a b) ...) ...)", "(m (1 2 3) (4))", "((1 (1 2) (1 3)) (4))"),
        ("(_ a (b ...))", "'(((a b) ...) (b a) ...)", "(m 1 (2 3))", "(((1 2) (1 3)) (2 1) (3 1))"),
        ("(_ (a ...) (b ...))", "'((a b ...) ...)", "(m (1 2) (3 4 5))", "((1 3 4 5) (2 3 4 5))"),
        ("(_ (a ...) (b ...))", "'((a (b ...)) ...)", "(m (1 2) ())", "((1 ()) (2 ()))"),
        ("(_ (a ...) (b ...))", "'((b ... a b ...) ...)", "(m (1 2) (3))", "((3 1 3) (3 2 3))"),
        ("(_ _ a _)", "'a", "(m 1 2 3)", "2"),
        ("(_ #(a b ...))", "'(a (b ...))", "(m #(1 2 3))", "(1 (2 3))"),
        ("(_ a ...)", "'#(a ... 0)", "(m 1 2)", "#(1 2 0)"),
        ("(_ a)", "'(a (... ...))", "(m 1)", "(1 ...)"),
        ("(_ a)", "'(... (a ...))", "(m 1)", "(1 ...)"),
        ("(_ 1 \"s\" #\\c a)", "'a", "(m 1 \"s\" #\\c 2)", "2"),
        ("(_ a)", "`(a ,a ,@(list a a))", "(m (+ 1 2))", "((+ 1 2) 3 3 3)")]
      @test with_rule(pattern, template, call) == eval_jil("'$expected")
    end
    @test eval_jil("(let-syntax ((m (syntax-rules ::: () ((_ a :::) '(a ::: ...))))) (m 1 2))") == eval_jil("'(1 2 ...)")
    # A literal is not special, even when it is the ellipsis
    @test eval_jil("(let-syntax ((m (syntax-rules (...) ((_ a ...) 'dots) ((_ a b) 'other)))) (list (m 1 ...) (m 1 2)))") ==
          list(:dots, :other)
  end

  @testset "The ellipsis matches any number of forms" begin
    for n in (0, 1, 2, 50)
      let forms = join(1:n, " ")
        @test with_rule("(_ a ...)", "(list a ...)", "(m $forms)") == list(1:n...)
        @test with_rule("(_ (a b) ...)", "(list (- b a) ...)", "(m $(join(("($i $(3i))" for i in 1:n), " ")))") ==
              list(2:2:2n...)
        for after in 0:2
          n >= after || continue
          let last = ["z$i" for i in 1:after]
            @test with_rule("(_ a ... $(join(last, " ")))", "(list (list a ...) $(join(last, " ")))", "(m $forms)") ==
                  list(list(1:n-after...), n-after+1:n...)
          end
        end
      end
    end
  end

  @testset "Literals" begin
    eval_jil("(define-syntax sr-if (syntax-rules (then else) ((_ c then t else e) (if c t e)) ((_ . r) 'no-match)))")
    @test eval_jil("(list (sr-if true then 1 else 2) (sr-if true else 1 then 2))") == list(1, Symbol("no-match"))
    # A local variable is not the literal
    @test eval_jil("(let ((else 1)) (sr-if true then 1 else 2))") == Symbol("no-match")
    # The literals inserted by other macros
    @test eval_jil("(let-syntax ((m (syntax-rules () ((_ x) (sr-if false then 1 else x))))) (m 3))") == 3
    @test eval_jil("(let-syntax ((m (syntax-rules () ((_ c x ...) (cond (c x ...) (else 'none)))))) (list (m true 1 2) (m false 1)))") ==
          list(2, :none)
  end

  @testset "Hygiene" begin
    @testset "The variables of the template are not the ones of the user" begin
      # The result does not depend on the name of the variables
      for (x, y) in Iterators.product(["temp", "a", "b", "result", "loop", "x"], ["temp", "b", "loop", "y"])
        x == y && continue
        @test with_macros("(let (($x 1) ($y 2)) (swap! $x $y) (list $x $y))") == list(2, 1)
        @test with_macros("(let (($x 5) ($y 2)) (my-or false false $x $y))") == 5
        @test with_macros("(let (($x 0) ($y 3)) (while (< $x $y) (set! $x (+ $x 1))) (list $x $y))") == list(3, 3)
        @test with_macros("(define ($x $y) (my-or false $y)) ($x 4)") == 4
      end
      eval_jil("(mutable-struct SrBox content)")
      @test with_macros("(let ((temp (SrBox 1)) (b 2)) (swap! (. temp content) b) (list (. temp content) b))") == list(2, 1)
    end

    @testset "All binding forms" begin
      for template in ["(let ((t 1)) (list t e))", "(let* ((t 1)) (list t e))", "(letrec ((t 1)) (list t e))",
                       "((lambda (t) (list t e)) 1)", "((lambda (t . r) (list t e)) 1)", "((lambda ((:: t Int)) (list t e)) 1)",
                       "((lambda ((kw t 1)) (list t e)))", "(let () (define t 1) (list t e))",
                       "(let () (define (t) 1) (list (t) e))", "(let () (define-values (t u) (values 1 2)) (list t e))",
                       "(let-values (((t u) (values 1 2))) (list t e))", "(let ((r nil)) (for (t (list 1)) (set! r (list t e))) r)",
                       "(do ((t 1 (+ t 1))) (true (list t e)))", "(guard (t (true (list t e))) (raise 1))",
                       "(let t ((u 1)) (list u e))", "(let-syntax ((t (syntax-rules () ((_) 1)))) (list (t) e))",
                       "(macrolet ((t () 1)) (list (t) e))", "(symbol-macrolet ((t 1)) (list t e))"]
        @testset "$template" for name in ("t", "u", "r", "other")
          @test eval_jil("(let (($name 'user)) (let-syntax ((m (syntax-rules () ((_ e) $template)))) (m $name)))") == list(1, :user)
        end
      end
    end

    @testset "The names of the template have the meaning of the definition" begin
      @test eval_jil("(let ([f (lambda (x) (+ x 1))])
                        (let-syntax ([f (syntax-rules () [(_ x) x])] [g (syntax-rules () [(_ x) (f x)])])
                          (list (f 1) (g 1))))") == list(1, 2)
      @test eval_jil("(let ([f (lambda (x) (+ x 1))])
                        (letrec-syntax ([f (syntax-rules () [(_ x) x])] [g (syntax-rules () [(_ x) (f x)])])
                          (list (f 1) (g 1))))") == list(1, 1)
      # Functions, macros and special forms
      @test with_macros("(let ((list +) (when *) (not list)) (define i 0) (while (< i 3) (set! i (+ i 1))) i)") == 3
      eval_jil("(define sr-global 'global) (define-syntax sr-get (syntax-rules () ((_) sr-global)))
                (define-syntax sr-set! (syntax-rules () ((_ v) (set! sr-global v))))")
      @test eval_jil("(let ((sr-global 'local)) (list (sr-get) sr-global))") == list(:global, :local)
      @test eval_jil("(let ((sr-global 'local)) (sr-set! 'changed) (list (sr-get) sr-global))") == list(:changed, :local)

      # The variables that shadow the one of the template
      for shadow in ["(let ((x 'inner)) (list (m) x))", "(let* ((x 'inner)) (list (m) x))", "((lambda (x) (list (m) x)) 'inner)",
                     "(let () (define x 'inner) (list (m) x))", "(let loop ((x 'inner)) (list (m) x))",
                     "(let ((r nil)) (for (x (list 'inner)) (set! r (list (m) x))) r)",
                     "(let-values (((x y) (values 'inner 1))) (list (m) x))",
                     "(let () (define (f x) (list (m) x)) (f 'inner))", "(guard (x (true (list (m) x))) (raise 'inner))"]
        @testset "$shadow" begin
          @test eval_jil("(let ((x 'outer)) (let-syntax ((m (syntax-rules () ((_) x)))) $shadow))") == list(:outer, :inner)
          @test eval_jil("(let ((x 'outer)) (define-syntax m (syntax-rules () ((_) x))) $shadow)") == list(:outer, :inner)
        end
      end
      @test eval_jil("(let ((x 1)) (let-syntax ((m (syntax-rules () ((_ v) (set! x v))))) (let ((x 2)) (m 3)) x))") == 3
    end

    @testset "Local macros that are only visible through others" begin
      @test eval_jil("(let ((x 1))
                        (let-syntax ((m (syntax-rules () ((_) x)))) (define-syntax k (syntax-rules () ((_) (m)))))
                        (let ((x 2)) (list (k) x)))") == list(1, 2)
      @test eval_jil("(let ((x 1))
                        (let-syntax ((def-k (syntax-rules () ((_ k) (define-syntax k (syntax-rules () ((_) x))))))) (def-k k))
                        (let ((x 2)) (list (k) x)))") == list(1, 2)
      @test eval_jil("(let ((count 0))
                        (let-syntax ((bump! (syntax-rules () ((_) (set! count (+ count 1))))))
                          (define-syntax tick (syntax-rules () ((_ e) (begin (bump!) e)))))
                        (let ((count 10)) (tick count) (tick count))
                        count)") == 2
      @test eval_jil("(let ((x 1))
                        (letrec-syntax ((a (syntax-rules () ((_) x) ((_ y) (b)))) (b (syntax-rules () ((_) (a)) ((_ y) (a y)))))
                          (define-syntax k (syntax-rules () ((_) (b 1)))))
                        (let ((x 2)) (list (k) x)))") == list(1, 2)
    end

    @testset "Special forms as variables of the template" begin
      for name in ("macro", "global", "if", "quote", "time", "type")
        @test eval_jil("(let-syntax ((m (syntax-rules () ((_ e) (let (($name 1)) (list $name e)))))) (let (($name 'user)) (m $name)))") ==
              list(1, :user)
      end
      @test eval_jil("(let-syntax ((m (syntax-rules () ((_ e) (if e `(a (,e) `(b ,(c ,e))) 'b))))) (m true))") ==
            eval_jil("`(a (,true) `(b ,(c ,true)))")
    end

    @testset "Other uses of the names" begin
      # A keyword parameter keeps its name, even when it is needed by a macro
      @test eval_jil("(let ((width 10))
                        (define-syntax wide? (syntax-rules () ((_ n) (> n width))))
                        (define (show-it (parameters (kw width 80)) s) (list s width))
                        (list (show-it (kw width 5) \"a\") (wide? 11)))") == list(list("a", 5), true)
      @test occursin("The variable x needed by the macro is hidden",
                     sprint(showerror, error_of(() -> eval_jil("(let ((x 1))
                                                                  (define-syntax m (syntax-rules () ((_) x)))
                                                                  (define (f (parameters (kw x 2))) (+ x (m)))
                                                                  (f))"))))
      # The name is inserted by another macro
      @test eval_jil("(define-syntax sr-def-kw (syntax-rules () ((_ n k) (define (n (parameters (kw k 2)) a) (* a k)))))
                      (define-syntax sr-def-scaled (syntax-rules () ((_ n) (sr-def-kw n scale))))
                      (sr-def-scaled sr-scaled2)
                      (list (sr-scaled2 3) (sr-scaled2 (kw scale 5) 3))") == list(6, 15)
      # Inline Julia code sees the variables of the user
      @test eval_jil("(let ((x 1)) (define-syntax m (syntax-rules () ((_) x))) (let ((x 2)) (list (m) x (julia \"x\"))))") ==
            list(1, 2, 2)
      # where the names that are not of variables do not change
      eval_jil("(define (sr_kwf (parameters (kw x 0))) x)")
      for (code, expected) in [
          "sr_kwf(; x)" => 2,
          "sr_kwf(x=x + 1)" => 3,
          "(x=x, y=1).x" => 2,
          "(; x).x" => 2,
          "begin g(; x=1) = 10x; g(x=5) end" => 50,
          "((; x) -> x)(; x=7)" => 7,
          "(x -> x + 1)(3)" => 4,
          "((x, y) = (5, 6); x)" => 5,
          ":(x + \$x)" => :(x + 2)]
        @testset "$code" begin
          @test eval_jil("(let ((x 1)) (define-syntax m (syntax-rules () ((_) x)))
                            (let ((x 2)) (julia \"$(code)\")))") == expected
        end
      end
      # A symbol macro that is defined in the scope around the macro that it needs
      @test eval_jil("(let ((x 1))
                        (let-syntax ((m (syntax-rules () ((_ n) (symbol-macro n x))))) (m k))
                        (let ((x 2)) (list k x)))") == list(1, 2)
      # A symbol macro outlives the expansion that defines it
      @test eval_jil("(let ((list 5)) (define-syntax m (syntax-rules () ((_ n) (symbol-macro n (list 1 2))))) list)") == 5
      @test eval_jil("(define-syntax sr-symbol (syntax-rules () ((_ n) (symbol-macro n (list 1 2)))))
                      (let ((list 5)) (sr-symbol k) k)") == list(1, 2)
    end

    @testset "Data, fields and keywords have the original names" begin
      @test with_rule("(_ e)", "'(temp e)", "(m temp)") == list(:temp, :temp)
      eval_jil("(define-syntax sr-point (syntax-rules () ((_ name) (struct name sr-x (:: sr-y Int)))))
                (sr-point SrPoint)
                (define-syntax sr-sum (syntax-rules () ((_ p) (+ (. p sr-x) (. p sr-y)))))
                (define-syntax sr-scaled (syntax-rules () ((_ name) (define (name (parameters (kw scale 2)) a) (* a scale)))))
                (sr-scaled sr-scale)")
      @test eval_jil("(let ((sr-x 7)) (sr-sum (SrPoint 3 4)))") == 7
      @test eval_jil("(list (sr-scale 3) (sr-scale (kw scale 5) 3))") == list(6, 15)
    end
  end

  @testset "Definitions" begin
    # At toplevel, the names are the ones in the template
    eval_jil("(define-syntax sr-counter (syntax-rules () ((_ name) (begin (define sr-state 0) (define (name) (set! sr-state (+ sr-state 1)) sr-state)))))
              (sr-counter sr-next)")
    @test eval_jil("(sr-next) (list (sr-next) sr-state)") == list(2, 2)
    # but not in a local scope
    @test eval_jil("(let () (sr-counter next) (define sr-state 'mine) (next) (list (next) sr-state))") == list(2, :mine)
    @test eval_jil("(let ((bind-to-zero 0)) (define-syntax bind-to-zero (syntax-rules () [(_ id) (define id 0)])) (bind-to-zero x) x)") == 0
    # In a body, the macros can be used before their definition
    @test eval_jil("(let ()
                      (define even? (lambda (x) (or (= x 0) (odd? (- x 1)))))
                      (define-syntax odd? (syntax-rules () [(_ x) (not (even? x))]))
                      (even? 10))")
    # The variables defined by macros are also known by the forms that are before them
    eval_jil("(define-syntax sr-def (syntax-rules () ((_ n v) (define n v))))
              (define-syntax sr-defs (syntax-rules () ((_) (begin)) ((_ (n v) d ...) (begin (sr-def n v) (sr-defs d ...)))))")
    @test eval_jil("(let ((x 1))
                      (define-syntax m (syntax-rules () ((_) x)))
                      (let () (define (f) x) (sr-def x 2) (list (f) x (m))))") == list(2, 2, 1)
    @test eval_jil("(let ((x 1))
                      (define-syntax m (syntax-rules () ((_) x)))
                      (let () (define (f) (set! x 5)) (sr-defs (y 0) (x 2)) (f) (list x (m))))") == list(5, 1)
    @test eval_jil("(let () (define-syntax m (syntax-rules () ((_) y))) (define (f) (m)) (begin 0 (sr-def y 2)) (f))") == 2
    @test eval_jil("(let ((x 1)) (let () (define (f) x) (let-syntax ((m (syntax-rules () ((_ n v) (define n v))))) (m x 2)) (f)))") == 2
    # but this one defines another x
    @test eval_jil("(let ((x 1)) (let () (define (f) x) (let-syntax ((m (syntax-rules () ((_ v) (define x v))))) (m 2)) (list (f) x)))") ==
          list(1, 1)
    # Each macro call is only expanded once, as the names in the expansion would be others
    @test eval_jil("(let ()
                      (define-syntax m (syntax-rules () ((_ get) (begin (define state 'known) (define-syntax get (syntax-rules () ((_) state)))))))
                      (define (f) (get))
                      (m get)
                      (list (f) (get)))") == list(:known, :known)
    # A local function with the name of a global macro
    @test eval_jil("(let () (define (sr-def a b) (list b a)) (sr-def 1 2))") == list(2, 1)
    # Macros that define macros
    eval_jil("(define-syntax sr-alias (syntax-rules () ((_ name other) (define-syntax name (syntax-rules () ((_ x (... ...)) (other x (... ...))))))))
              (sr-alias sr-plus +)
              (sr-alias sr-let let)")
    @test eval_jil("(sr-let ((+ -)) (sr-plus 1 2 3))") == 6
    # A definition replaces the previous one
    @test eval_jil("(defmacro (sr-old) ''macro) (define-syntax sr-old (syntax-rules () ((_) 'syntax))) (sr-old)") == :syntax
    @test eval_jil("(define-syntax sr-old (syntax-rules () ((_) 'new))) (sr-old)") == :new
    @test eval_jil("(defmacro (sr-old) ''macro) (sr-old)") == :macro
    @test eval_jil("(define-syntax sr-doc \"Twice.\" (syntax-rules () ((_ x) (* 2 x)))) (sr-doc 4)") == 8
    @test occursin("Twice.", string(eval_jil("(@doc sr-doc)")))
  end

  # The macro calls of a body are expanded before converting any form
  @testset "The innermost definition is used" begin
    eval_jil("(define-syntax sr-outer (syntax-rules () ((_ x) 'outer)))
              (defmacro (sr-old-define name value) `(define ,name ,value))")
    @testset "$definition" for definition in [
        "(macro sr-outer (x) ''inner)",
        "(defmacro (sr-outer x) ''inner) 0",
        "(symbol-macro sr-outer (lambda (x) 'inner))",
        "(sr-old-define sr-outer (lambda (x) 'inner))",
        "(@inline (define (sr-outer x) 'inner))",
        "(define-syntax sr-outer (syntax-rules () ((_ x) 'inner)))",
        "(define (sr-outer x) 'inner)"]
      @test eval_jil("(let () $definition (sr-outer 1))") === :inner
      @test eval_jil("(let () $definition (list (sr-outer 1)))") == list(:inner)
    end
    # The rules of the outer macro do not matter
    @test eval_jil("(let () (macro sr-outer (x y) `(+ ,x ,y)) (sr-outer 1 2))") == 3
    @test eval_jil("(let-syntax () (define-syntax sr-again (syntax-rules () ((_) 'old))) (sr-again))") === :old
    @test eval_jil("(let-syntax () (define-syntax sr-again (syntax-rules () ((_) 'new))) (sr-again))") === :new
  end

  @testset "Inserted globals" begin
    eval_jil("(define-syntax sr-log! (syntax-rules () ((_ e) (begin (global sr-count) (set! sr-count e) sr-count))))
              (define-syntax sr-counter
                (syntax-rules () ((_ f) (begin (global (define sr-cnt 0)) (define (f) (set! sr-cnt (+ sr-cnt 1)) sr-cnt)))))")
    @test eval_jil("(define (sr-logged sr-count) (list (sr-log! 5) sr-count)) (sr-logged 1)") == list(5, 1)
    @test eval_jil("sr-count") == 5
    @test eval_jil("(let ((sr-cnt 'mine)) (sr-counter f) (f) (list (f) sr-cnt))") == list(2, :mine)
  end

  @testset "In place of other macros" begin
    @test with_macros("(define a 1) (define result 0) (list (my-or false false 3 false) (my-or) (my-or a))") == list(3, false, 1)
    @test eval_jil("(let ()
                      (define-syntax when (syntax-rules () [(_ test body ...) (if test (begin body ...) 'no)]))
                      (define-syntax unless (syntax-rules () [(_ test body ...) (when (not test) body ...)]))
                      (list (when true 1 2) (when false 1) (unless false 1 3) (unless true 1)))") == list(2, :no, 3, :no)
  end

  @testset "Modules" begin
    eval_jil("(module SrModule
                (export sr-add2 sr-bump! sr-total sr-hidden-call)
                (define-syntax sr-add2 (syntax-rules () ((_ x) (plus x two))))
                (define (plus a b) (+ a b))
                (define two 2)
                (define total 0)
                (define (sr-total) total)
                (define-syntax sr-bump! (syntax-rules () ((_ n) (set! total (+ total n)))))
                (define-syntax hidden (syntax-rules () ((_ x) (list 'hidden x two))))
                (define-syntax sr-hidden-call (syntax-rules () ((_ x) (hidden x)))))
              (using .SrModule)")
    @test eval_jil("(define two 'mine) (sr-add2 3)") == 5
    @test eval_jil("(let ((plus -) (two 0)) (sr-add2 3))") == 5
    @test eval_jil("(sr-bump! 2) (let ((total 'x)) (sr-bump! 3)) (sr-total)") == 5
    @test eval_jil("(sr-hidden-call two)") == list(:hidden, :mine, 2)
    # The definitions in the module that uses the macro, and the references to them
    eval_jil("(module SrDefs
                (export sr-def-count sr-def-even sr-def-point sr-def-class sr-def-enum)
                (define count (lambda (n) 'other))
                (define-syntax sr-def-count
                  (syntax-rules () ((_) (define count (lambda (n) (if (= n 0) 'mine (count (- n 1))))))))
                (define-syntax sr-def-point
                  (syntax-rules () ((_) (begin (define (sr-make) (SrPt 1)) (struct SrPt x)))))
                (define-syntax sr-def-class (syntax-rules () ((_ n) (defclass n () (x (first :initform 3 :reader sr-first))))))
                (define-syntax sr-def-enum (syntax-rules () ((_) (@enum SrColor sr_red sr_green)))))
              (using .SrDefs)
              (sr-def-count) (sr-def-point) (sr-def-class SrClass) (sr-def-enum)")
    @test eval_jil("(list (count 0) (count 3))") == list(:mine, :mine)
    @test eval_jil("(. (sr-make) x)") == 1
    @test eval_jil("(sr-first (new SrClass (kw x 1)))") == 3
    @test eval_jil("(Int sr_green)") == 1
    # In another module, the names in the template that only its other macros define
    eval_jil("(module SrMacros
                (export sr-class sr-enum sr-later sr-later-old sr-later-mine sr-rate)
                (define rate 10)
                (define (helper3 n) 'module)
                (define-syntax my-define (syntax-rules () ((_ a b) (define a b))))
                (defmacro (old-define a b) `(define ,a ,b))
                (define-syntax sr-class
                  (syntax-rules () ((_ f) (begin (defclass K1 () ((a :reader k1a))) (define (f x) (k1a (new K1 (kw a x))))))))
                (define-syntax sr-enum
                  (syntax-rules () ((_ f) (begin (@enum SrShade sr_light sr_dark) (define (f) sr_dark)))))
                (define-syntax sr-later
                  (syntax-rules () ((_ f) (begin (define (f n) (if (= n 0) 0 (helper n))) (my-define helper (lambda (n) (f (- n 1))))))))
                (define-syntax sr-later-old
                  (syntax-rules () ((_ f) (begin (define (f n) (helper2 n)) (old-define helper2 (lambda (n) n))))))
                (define-syntax sr-later-mine
                  (syntax-rules () ((_ f) (begin (define (f n) (helper3 n)) (my-define helper3 (lambda (n) 'mine))))))
                (define-syntax sr-rate (syntax-rules () ((_ n) (symbol-macro n (* 2 rate))))))
              (using .SrMacros)")
    @test eval_jil("(sr-class sr-k) (sr-k 1)") == 1
    @test eval_jil("(sr-enum sr-shade) (Int (sr-shade))") == 1
    @test eval_jil("(sr-later sr-f1) (sr-f1 3)") == 0
    @test eval_jil("(sr-later-old sr-f2) (sr-f2 3)") == 3
    @test eval_jil("(sr-later-mine sr-f3) (sr-f3 3)") === :mine
    @test eval_jil("(define rate 99) (sr-rate sr-double) sr-double") == 20
    @test eval_jil("(let ((rate 1)) (sr-rate double) (list double rate))") == list(20, 1)
    # A Julia macro inside a function
    @test eval_jil("(define sr-defined 3) (define-syntax sr-defined? (syntax-rules () ((_) (@isdefined sr-defined))))
                    (define (sr-check) (sr-defined?)) (sr-check)")
    # In Julia code
    @test Core.eval(Here, jil"(let ((two 1)) (sr-add2 two))") == 3
  end

  @testset "Errors" begin
    for (text, message) in [
        "(define-syntax m (syntax-rules () ((_ a ...) (list a))))" => "The variable a needs more ellipses in the template",
        "(define-syntax m (syntax-rules () ((_ a) (list a ...))))" => "There is nothing to repeat in the template a",
        "(define-syntax m (syntax-rules () ((_ a a) 1)))" => "The variable a occurs more than once in the pattern",
        "(define-syntax m (syntax-rules () ((_ a ... b ...) 1)))" => "has more than one ellipsis",
        "(define-syntax m (syntax-rules () ((_ ... a) 1)))" => "The ellipsis is not after another pattern",
        "(define-syntax m (syntax-rules () ((_ a) (... a b))))" => "The ellipsis is not after another template",
        "(define-syntax m (syntax-rules () (_ 1)))" => "The pattern _ is not a list",
        "(define-syntax m (syntax-rules () ((_ a))))" => "A rule must have a pattern and a template",
        "(define-syntax m (syntax-rules a))" => "syntax-rules requires a list of literals",
        "(define-syntax m (syntax-rules (1) ((_) 1)))" => "The literals of syntax-rules must be a list of names",
        "(define-syntax m (lambda (x) x))" => "The definition of a macro must be a syntax-rules",
        "(define-syntax (m x) x)" => "(m x) is not the name of a macro",
        "(define-syntax if (syntax-rules () ((_) 1)))" => "if is a special form",
        "(letrec-syntax ((m)) 1)" => "letrec-syntax requires lists with the name of a macro and a syntax-rules, but got (m)",
        "(let-syntax (m (syntax-rules () ((_) 1))) (m))" => "let-syntax requires lists with the name of a macro and a syntax-rules, but got m",
        "(define-syntax m (syntax-rules () ((_ (a ...)) '((a ...) ...))))" => "There is nothing to repeat in the template (a ...)",
        "(define-syntax m (syntax-rules () ((_ a) '#(... a))))" => "The ellipsis is not after another template",
        "(define-syntax m (syntax-rules () ((_ a) '#(... ...))))" => "The ellipsis is not after another template",
        "(define-syntax m (syntax-rules () (((_ a)) a)))" => "The pattern ((_ a)) is not a list that starts with the name",
        "(define-syntax m (syntax-rules () . 5))" => "The definition of a macro must be a syntax-rules",
        "(define-syntax)" => "define-syntax requires arguments",
        "(let-syntax)" => "let-syntax requires arguments",
        "(letrec-syntax)" => "letrec-syntax requires arguments",
        "(syntax-error)" => "syntax-error requires arguments",
        "(let-syntax x 1)" => "let-syntax requires a list of macros, but got x",
        # The names inserted by a template are shown as they were written
        "(let-syntax ((m (syntax-rules () ((_ x) (lambda ((t 1)) x))))) (m 3))" => "(t 1) is not a parameter",
        "(let-syntax ((m (syntax-rules () ((_) (let-syntax ((n (syntax-rules () ((_ y y) 1)))) (n 1 1)))))) (m))" => "The variable y occurs more",
        "(let-syntax ((m (syntax-rules () ((_ a) a)))) (m 1 2))" => "No rule of the macro matches (m 1 2)",
        "(let-syntax ((m (syntax-rules () ((_ (a ...) (b ...)) '((a b) ...))))) (m (1) (2 3)))" => "have different numbers of forms",
        "(let-syntax ((m (syntax-rules () ((_ x) (syntax-error \"wrong use:\" x temp))))) (m (1 2)))" => "wrong use: (1 2) temp"]
      @testset "$text" begin
        @test occursin(message, sprint(showerror, error_of(() -> eval_jil(text))))
      end
    end
    # The location is the one of the wrong form
    @test occursin("none:4", sprint(showerror, error_of(() -> eval_jil("(let-syntax ((m (syntax-rules () ((_ a) a))))\n  1\n  (m 1 2))"))))
  end

  @testset "Long forms" begin
    let n = 10_000
      @test eval_jil("(let-syntax ((m (syntax-rules () ((_ a ...) (length '(a ...)))))) (m $(join(1:n, " "))))") == n
    end
  end

  @testset "Recursive macros" begin
    eval_jil("(define-syntax sr-reversed
                (syntax-rules () ((_ () (a ...)) '(a ...)) ((_ (x y ...) (a ...)) (sr-reversed (y ...) (x a ...)))))")
    # Compiling something for each level would take tens of seconds
    @test @elapsed(@test eval_jil("(let () (sr-reversed ($(join(1:200, " "))) ()))") == list(200:-1:1...)) < 10
    # Overflowing the stack might corrupt the state of Julia
    eval_jil("(define-syntax sr-endless (syntax-rules () ((_) (sr-endless))))
              (define-syntax sr-endless-args (syntax-rules () ((_ x ...) (list 0 (sr-endless-args x ... 1)))))
              (define-syntax sr-self (syntax-rules () ((_ x) (x x))))
              (define-syntax sr-endless-body (syntax-rules () ((_) (begin (sr-endless-body) (sr-endless-body)))))")
    @testset "$text" for (text, name) in [
        "(sr-endless)" => "sr-endless",
        "(let () (sr-endless))" => "sr-endless",
        "(let () 0 (sr-endless))" => "sr-endless",
        "(let () (sr-endless-args) 0)" => "sr-endless-args",
        "(let () 0 (sr-endless-body))" => "sr-endless-body",
        "(sr-self sr-self)" => "sr-self",
        "(let () 0 (sr-self sr-self))" => "sr-self",
        "(letrec-syntax ((a (syntax-rules () ((_) (b)))) (b (syntax-rules () ((_) (a))))) (a))" => "a"]
      @test occursin("The expansion of $name has more than 1000 nested macro calls, at none:2",
                     sprint(showerror, error_of(() -> eval_jil(text))))
      # The next expansions start again
      @test eval_jil("(let () 0 (sr-reversed (1 2 3) ()))") == list(3, 2, 1)
    end
    # The calls that are in the limit, also when several tasks convert them at the same time
    let calls(n) = "(let () 0 (sr-reversed ($(join(1:n, " "))) ()))"
      @test eval_jil(calls(999)) == list(999:-1:1...)
      @test occursin("nested macro calls", sprint(showerror, error_of(() -> eval_jil(calls(1000)))))
    end
    eval_jil("(macro sr-slow () (sleep 0.001) 0) (define-syntax sr-wait (syntax-rules () ((_ x) (let () (sr-slow) x))))")
    @sync for i in 1:1100
      @async eval_jil("(sr-wait $i)")
    end
    @test eval_jil("(sr-wait 'ok)") === :ok
  end
end

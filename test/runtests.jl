using JiL
using Test
using LinearAlgebra: LinearAlgebra
using Random: Xoshiro

@testset "JiL.jl" begin
    @test jilEval"(eqv? 'a 'a)" == true
    @test jilEval"(eqv? 'a 'b)" == false
    @test jilEval"(eqv? 2 2)" == true
    @test jilEval"(eqv? 2 2.0)" == false
    @test jilEval"(eqv? '() '())" == true
    @test jilEval"(eqv? 100000000 100000000)" == true
    @test jilEval"(eqv? 0.0 +nan.0)" == false
    #@test jilEval"(eqv? (cons 1 2) (cons 1 2))" == false
    @test jilEval"(eqv? (lambda () 1) (lambda () 2))" == false
    @test jilEval"(let ((p (lambda (x) x))) (eqv? p p))" == true
    @test jilEval"(eqv? #f 'nil)" == false
    @test jil"(def foo 1)" == julia"foo = 1"
    @test jil"(def (foo x) 1)" == julia"foo(x) = begin 1 end"
    @test jil"(def (foo x (... y)) 1)" == julia"foo(x, y...) = begin 1 end"
    @test jil"(def (foo x (kw y 2)) 1)" == julia"foo(x, y=2) = begin 1 end"
    @test jil"(define foo 1)" == julia"foo = 1"
    @test jil"(define (foo x) 1)" == julia"foo(x) = begin 1 end"
    @test jil"(define (foo x . y) 1)".args[1] == julia"foo(x, y...) = begin 1 end".args[1]
    @test jil"(define (fact n)
                (if (= n 0)
                  1 
                  (* n (fact (- n 1)))))" ==
        julia"fact(n) = begin
                          if n == 0
                              1
                          else
                              n * fact(n - 1)
                          end
                        end"
    @test jil"(def (quux x (... args)) (tuple x (... args)))" ==
        julia"quux(x, args...) = (x, args...)"

    @test jilEval"(define x 28)" == 28
    @test jilEval"(+ 3 4)" == 7
    @test jilEval"((if false + *) 3 4)" == 12
    @test jilEval"((lambda (x) (+ x x)) 4)" == 8
    @test jilEval"(begin
                    (define reverse-subtract
                      (lambda (x y) (- y x)))
                    (reverse-subtract 7 10))" == 3
    @test jilEval"(begin
                    (define add4
                      (let ((x 4))
                         (lambda (y) (+ x y))))
                    (add4 6))" == 10
    @test jilEval"((lambda x x) 3 4 5 6)" == list(3, 4, 5, 6)
    @test jilEval"((lambda (x y . z) z) 3 4 5 6)" == list(5, 6)
    @test jilEval"(if (> 3 2) 'yes 'no)" == :yes
    @test jilEval"(if (> 2 3) 'yes 'no)" == :no
    @test jilEval"(if (> 3 2)
                     (- 3 2)
                     (+ 3 2))" == 1
    @test jilEval"(begin (define x 2) (+ x 1))" == 3
    @test jilEval"(set! x 4)" == 4
    @test jilEval"(+ x 1)" == 5
    @test jilEval"(cond ((> 3 2) 'greater) ((< 3 2) 'less))" == :greater
    @test jilEval"(cond ((> 3 3) 'greater) ((< 3 3) 'less) (else 'equal))" == :equal
    @test jilEval"(cond ((assv 'b '((a 1) (b 2))) => cadr) (else false))" == 2
    @test jilEval"(case (* 2 3)
                    ((2 3 5 7) 'prime)
                    ((1 4 6 8 9) 'composite))" == :composite
    @test jilEval"(case (car '(c d))
                    ((a) 'a)
                    ((b) 'b))" == false
    @test jilEval"(case (car '(c d))
                    ((a e i o u) 'vowel)
                    ((w y) 'semivowel)
                    (else => (lambda (x) x)))" == :c
    @test jilEval"(or (= 2 2) (> 2 1))" == true
    @test jilEval"(or (= 2 2) (< 2 1))" == true
    @test jilEval"(or false false false)" == false
    #@test jilEval"(or (memq 'b '(a b c)) (/ 3 0))" == list(:b, :c) TypeError: non-boolean (Cons{Symbol}) used in boolean context
    @test jilEval"(let ((x 2) (y 3)) (* x y))" == 6
    @test jilEval"(let ((x 2) (y 3))
                    (let ((x 7)
                          (z (+ x y)))
                      (* z x)))" == 35
    @test jilEval"(let ((x 2) (y 3))
                    (let* ((x 7)
                           (z (+ x y)))
                      (* z x)))" == 70
    @test jilEval"(letrec ((even?
                             (lambda (n)
                               (if (zero? n)
                                 true
                                 (odd? (- n 1)))))
                           (odd?
                             (lambda (n)
                               (if (zero? n)
                                 false
                                 (even? (- n 1))))))
                    (even? 88))" == true
    @test jilEval"(letrec* ((p
                              (lambda (x)
                                (+ 1 (q (- x 1)))))
                            (q
                              (lambda (y)
                                (if (zero? y)
                                  0
                                  (+ 1 (p (- y 1))))))
                            (x (p 5))
                            (y x))
                    y)" == 5
    @test jilEval"(letrec* ((a 42)
                            (b (+ a 10)))
                    (* a b))" == 2184
    @test jilEval"(let-values (((root rem) (exact-integer-sqrt 32)))
                    (* root rem))" == 35

    @test jilEval"(let ((a 'a) (b 'b) (x 'x) (y 'y))
                    (let*-values (((a b) (values x y))
                                  ((x y) (values a b)))
                      (list a b x y)))" == jilEval"'(x y x y)"              
    jilEval"(define x 0)"
    @test jilEval"(and (= x 0)
                       (begin (set! x 5)
                              (+ x 1)))" == 6
    @test jilEval"(do ((vec (make-vector 5))
                       (i 0 (+ i 1)))
                       ((= i 5) vec)
                       (vector-set! vec i i))" == jilEval"#(0 1 2 3 4)"
    @test jilEval"(let ((x '(1 3 5 7 9)))
                    (do ((x x (cdr x))
                         (sum 0 (+ sum (car x))))
                      ((null? x) sum)))" == 25
    @test jilEval"(let loop ((numbers '(3 -2 1 6 -5))
                             (nonneg '())
                             (neg '()))
                    (cond ((null? numbers) (list nonneg neg))
                          ((>= (car numbers) 0)
                           (loop (cdr numbers)
                                 (cons (car numbers) nonneg)
                                 neg))
                          ((< (car numbers) 0)
                           (loop (cdr numbers)
                                 nonneg
                                 (cons (car numbers) neg)))))" == jilEval"'((6 1 3) (-5 -2))"

    @test jilEval"(force (delay (+ 1 2)))" == 3
    @test jilEval"(let ((p (delay (+ 1 2))))
                    (list (force p) (force p)))" == jilEval"'(3 3)"

    @test jilEval"(begin
                    (define integers
                      (letrec ((next
                                 (lambda (n)
                                   (delay (cons n (next (+ n 1)))))))
                        (next 0)))
                    (define lhead
                      (lambda (stream) (car (force stream))))
                    (define ltail
                      (lambda (stream) (cdr (force stream))))
                    (lhead (ltail (ltail integers))))" == 2
    @test jilEval"(begin
                    (define (stream-filter p? s)
                      (delay-force
                        (if (null? (force s))
                          (delay '())
                          (let ((h (car (force s)))
                                (t (cdr (force s))))
                            (if (p? h)
                              (delay (cons h (stream-filter p? t)))
                              (stream-filter p? t))))))
                    (lhead (ltail (ltail (stream-filter odd? integers)))))" == 5

    jilEval"(begin
              (define count 0)
              (define p
                (delay 
                  (begin
                    (set! count (+ count 1))
                    (if (> count x)
                      count
                      (force p)))))
              (define x 5)
              p)"
    @test jilEval"(force p)" == 6
    @test jilEval"(isa p promise)"
    @test jilEval"(begin
                    (set! x 10)
                    (force p))" == 6
    jilEval"""(define radix
                (make-parameter
                  10
                  (lambda (x)
                    (if (and (exact-integer? x) (<= 2 x 16))
                      x
                      (error "invalid radix")))))"""
    jilEval"(define (f n) (number->string n (radix)))"
    @test jilEval"(f 12)" == "12"
    @test jilEval"(parameterize ((radix 2))
                    (f 12))" == "1100"
    @test jilEval"(f 12)" == "12"
    #jilEval"(radix 16)"
#    @test jilEval"(parameterize ((radix 0))
#                    (f 12))" == error 
# 
    @test jilEval"(guard (condition
                            ((assq 'a condition) => cdr)
                            ((assq 'b condition)))
                    (raise (list (cons 'a 42))))" == 42
    @test jilEval"(guard (condition
                            ((assq 'a condition) => cdr)
                            ((assq 'b condition)))
                    (raise (list (cons 'b 23))))" == jilEval"'(b . 23)"
    @test jilEval"`(list ,(+ 1 2) 4)" == jilEval"'(list 3 4)"
    @test jilEval"(let ((name 'a)) `(list ,name ',name))" == jilEval"'(list a (quote a))"
    @test jilEval"`(a ,(+ 1 2) ,@(map abs '(4 -5 6)) b)" == jilEval"'(a 3 4 5 6 b)"
    @test jilEval"`((foo ,(- 10 3)) ,@(cdr '(c)) . ,(car '(cons)))" == jilEval"'((foo 7) . cons)"
    @test jilEval"`#(10 5 ,(sqrt 4) ,@(map sqrt '(16 9)) 8)" == jilEval"'#(10 5 2 4 3 8)"
    @test jilEval"(let ((foo '(foo bar)) (@baz 'baz))
                    `(list ,@foo , @baz))" == jilEval"'(list foo bar baz)"
    #@test jilEval"`(a `(b ,(+ 1 2) ,(foo ,(+ 1 3) d) e) f)" == jilEval"'(a `(b ,(+ 1 2) ,(foo 4 d) e) f)" Backquote needs to be improved to handle double backquote
    #@test jilEval"(let ((name1 'x)  Backquote needs to be improved to handle double backquote
    #                    (name2 'y))
    #                `(a `(b ,,name1 ,',name2 d) e))" == jilEval"'(a `(b ,x ,'y d) e)"
    @test jilEval"(quasiquote (list (unquote (+ 1 2)) 4))" == jilEval"'(list 3 4)"
    @test jilEval"'(quasiquote (list (unquote (+ 1 2)) 4))" == jilEval"'`(list ,(+ 1 2) 4)"
    @test jilEval"(let ((x 5))
                    (define foo (lambda (y) (bar x y)))
                    (define bar (lambda (a b) (+ (* a b) a)))
                    (foo (+ x 3)))" == 45

    @test jilEval"(begin (define-values (x y) (exact-integer-sqrt 17))
                         (list x y))" == jilEval"'(4 1)"
    @test jilEval"(let ()
                    (define-values (x y) (values 1 2))
                    (+ x y))" == 3
    @test jilEval"(begin
                    (define gen-counter
                      (lambda ()
                        (let ((n 0))
                          (lambda () (set! n (+ n 1)) n))))
                  (let ((g (gen-counter)))
                    (eqv? g g)))" == true
    @test jilEval"(eqv? (gen-counter) (gen-counter))" == false
    @test jilEval"(begin
                    (define gen-loser
                      (lambda ()
                        (let ((n 0))
                          (lambda () (set! n (+ n 1)) 27))))
                    (let ((g (gen-loser)))
                      (eqv? g g)))" == true
    @test jilEval"(eqv? (gen-loser) (gen-loser))" == false # unspecified
    @test jilEval"(letrec ((f (lambda () (if (eqv? f g) 'both 'f)))
                           (g (lambda () (if (eqv? f g) 'both 'g))))
                    (eqv? f g))" == false # unspecified
    @test jilEval"(letrec ((f (lambda () (if (eqv? f g) 'f 'both)))
                           (g (lambda () (if (eqv? f g) 'g 'both))))
                    (eqv? f g))" == false
    @test jilEval"(eqv? '(a) '(a))" == true # unspecified
    @test jilEval"""(eqv? "a" "a")""" == true # unspecified
    @test jilEval"(eqv? '(b) (cdr '(a b)))" == true # unspecified
    @test jilEval"(let ((x '(a))) (eqv? x x))" == true
    @test jilEval"(eq? 'a 'a)" == true
    @test jilEval"(eq? '(a) '(a))" == true # unspecified
    @test jilEval"(eq? (list 'a) (list 'a))" == true # === on immutables work by comparing bit representations, not memory addresses
    @test jilEval"""(eq? "a" "a")""" == true # unspecified
    @test jilEval"""(eq? "" "")""" == true # unspecified
    @test jilEval"(eq? '() '())" == true
    @test jilEval"(eq? 2 2)" == true # unspecified
    @test jilEval"(eq? #\A #\A)" == true # unspecified
    @test jilEval"(eq? car car)" == true
    @test jilEval"(let ((n (+ 2 3)))
                    (eq? n n))" == true # unspecified
    @test jilEval"(let ((x '(a)))
                    (eq? x x))" == true
    @test jilEval"(let ((x '#()))
                    (eq? x x))" == true
    @test jilEval"(let ((p (lambda (x) x)))
                    (eq? p p))" == true
    @test jilEval"(equal? 'a 'a)" == true
    @test jilEval"(equal? '(a) '(a))" == true
    @test jilEval"(equal? '(a (b) c) '(a (b) c))" == true
    @test jilEval"""(equal? "abc" "abc")""" == true
    @test jilEval"(equal? 2 2)" == true
    @test jilEval"(equal? (make-vector 5 'a) (make-vector 5 'a))" == true
    #@test jilEval"(equal? '#1=(a b . #1#) '#2=(a b a b . #2#))" == true JiL does not support circular lists.
    @test jilEval"(equal? (lambda (x) x) (lambda (y) y))" == false # unspecified
    #@test jilEval"(complex? 3+4i)" == true
    @test jilEval"(complex? 3)" == true
    @test jilEval"(real? 3)" == true
    #@test jilEval"(real? -2.5+0i)" == true
    #@test jilEval"(real? -2.5+0.0i)" == false
    @test jilEval"(real? #e1e10)" == true
    @test jilEval"(real? +inf.0)" == true
    @test jilEval"(real? +nan.0)" == true
    @test jilEval"(rational? -inf.0)" == false
    #@test jilEval"(rational? 3.5)" == true 
    @test jilEval"(rational? 6/10)" == true
    @test jilEval"(rational? 6/3)" == true
    #@test jilEval"(integer? 3+0i)" == true
    @test jilEval"(integer? 3.0)" == true
    @test jilEval"(integer? 8/4)" == true
    @test jilEval"(exact? 3.0)" == false
    @test jilEval"(exact? #e3.0)" == true
    @test jilEval"(inexact? 3.)" == true
    @test jilEval"(exact-integer? 32)" == true
    @test jilEval"(exact-integer? 32.0)" == false
    @test jilEval"(exact-integer? 32/5)" == false
    @test jilEval"(finite? 3)" == true
    @test jilEval"(finite? +inf.0)" == false
    #@test jilEval"(finite? 3.0+inf.0i)" == false
    @test jilEval"(infinite? 3)" == false
    @test jilEval"(infinite? +inf.0)" == true
    @test jilEval"(infinite? +nan.0)" == false
    #@test jilEval"(infinite? 3.0+inf.0i)" == true
    @test jilEval"(nan? +nan.0)" == true
    @test jilEval"(nan? 32)" == false
    #@test jilEval"(nan? +nan.0+5.0i)" == true
    #@test jilEval"(nan? 1+2i)" == false
    @test jilEval"(max 3 4)" == 4 # exact
    @test jilEval"(max 3.9 4)" == 4.0 # inexact
    @test jilEval"(+ 3 4)" == 7
    @test jilEval"(+ 3)" == 3
    # @test jilEval"(+)" == 0 Not possible, as the return type depends on the type of argument
    @test jilEval"(* 4)" == 4
    # @test jilEval"(*)" == 1 Not possible, as the return type depends on the type of argument
    @test jilEval"(- 3 4)" == -1
    #@test jilEval"(- 3 4 5)" == -6 Not generalized
    @test jilEval"(- 3)" == -3
    #@test jilEval"(/ 3 4 5)" == 3/20 Not generalized neither computes fractions from integers
    #@test jilEval"(/ 3)" == 1/3
    @test jilEval"(floor/ 5 2)" == (2, 1)
    @test jilEval"(floor/ -5 2)" == (-3, 1)
    @test jilEval"(floor/ 5 -2)" == (-3, -1)
    @test jilEval"(floor/ -5 -2)" == (2, -1)
    @test jilEval"(truncate/ 5 2)" == (2, 1)
    @test jilEval"(truncate/ -5 2)" == (-2, -1)
    @test jilEval"(truncate/ 5 -2)" == (-2, 1)
    @test jilEval"(truncate/ -5 -2)" == (2, -1)
    @test jilEval"(truncate/ -5.0 -2)" == (2.0, -1.0)
    @test jilEval"(gcd 32 -36)" == 4
    #@test jilEval"(gcd)" == 0 Not generalized
    @test jilEval"(lcm 32 -36)" == 288
    #@test jilEval"(lcm 32.0 -36)" == 288.0 # inexact
    #@test jilEval"(lcm)" == 1 Not generalized
    #@test jilEval"(numerator (/ 6 4))" == 3 Only applicable to Rational
    #@test jilEval"(denominator (/ 6 4))" == 2 Only applicable to Rational
    #@test jilEval"(denominator (inexact (/ 6 4)))" == 2.0 Only applicable to Rational
    @test jilEval"(floor -4.3)" == -5.0
    @test jilEval"(ceiling -4.3)" == -4.0
    @test jilEval"(truncate -4.3)" == -4.0
    @test jilEval"(round -4.3)" == -4.0
    @test jilEval"(floor 3.5)" == 3.0
    @test jilEval"(ceiling 3.5)" == 4.0
    @test jilEval"(truncate 3.5)" == 3.0
    @test jilEval"(round 3.5)" == 4.0 # inexact
    @test jilEval"(round 7/2)" == 4 # exact
    @test jilEval"(round 7)" == 7
    #@test jilEval"(rationalize (exact .3) 1/10)" == 1/3 # exact
    #@test jilEval"(rationalize .3 1/10)" == #i1/3 # inexact
    @test jilEval"(square 42)" == 1764
    @test jilEval"(square 2.0)" == 4.0
    @test jilEval"(sqrt 9)" == 3
    #@test jilEval"(sqrt -1)" == +i
    @test jilEval"(exact-integer-sqrt 4)" == (2, 0)
    @test jilEval"(exact-integer-sqrt 5)" == (2, 1)
    @test jilEval"""(string->number "100")""" == 100
    @test jilEval"""(string->number "100" 16)""" == 256
    @test jilEval"""(string->number "1e2")""" == 100.0
    @test jilEval"true" == true
    @test jilEval"false" == false
    @test jilEval"'false" == false
    @test jilEval"(not true)" == false
    #@test jilEval"(not 3)" == false
    #@test jilEval"(not (list 3))" == false
    @test jilEval"(not false)" == true
    #@test jilEval"(not '())" == false
    #@test jilEval"(not (list))" == false
    #@test jilEval"(not 'nil)" == false
    @test jilEval"(boolean? false)" == true
    @test jilEval"(boolean? 0)" == false
    @test jilEval"(boolean? '())" == false
    @test jilEval"(begin (define x (list 'a 'b 'c)) (define y x) y)" == jilEval"'(a b c)"
    @test jilEval"(list? y)" == true
    #@test jilEval"(set-cdr! x 4)" == unspecified

    @test jilEval"(pair? '(a . b))" == true
    @test jilEval"(pair? '(a b c))" == true
    @test jilEval"(pair? '())" == false
    @test jilEval"(pair? '#(a b))" == false

    @test jilEval"(cons 'a '())" == jilEval"'(a)"
    @test jilEval"(cons '(a) '(b c d))" == jilEval"'((a) b c d)"
    @test jilEval"""(cons "a" '(b c))""" == jilEval"""'("a" b c)"""
    @test jilEval"(cons 'a 3)" == jilEval"'(a . 3)"
    @test jilEval"(cons '(a b) 'c)" == jilEval"'((a b) . c)"

    @test jilEval"(car '(a b c))" == jilEval"'a"
    @test jilEval"(car '((a) b c d))" == jilEval"'(a)"
    @test jilEval"(car '(1 . 2))" == 1
    @test_throws "applied to an empty list" jilEval"(car '())"

    @test jilEval"(cdr '((a) b c d))" == jilEval"'(b c d)"
    @test jilEval"(cdr '(1 . 2))" == 2
    @test_throws "applied to an empty list" jilEval"(cdr '())"

    @test jilEval"(list? '(a b c))" == true
    @test jilEval"(list? '())" == true
    @test jilEval"(list? '(a . b))" == false
    #@test jilEval"(let ((x (list 'a))) (set-cdr! x x) (list? x))" == false

    @test jilEval"(list 'a (+ 3 4) 'c)" == jilEval"'(a 7 c)"
    @test jilEval"(list)" == jilEval"'()"

    @test jilEval"(length '(a b c))" == 3
    @test jilEval"(length '(a (b) (c d e)))" == 3
    @test jilEval"(length '())" == 0

    @test jilEval"(append '(x) '(y))" == jilEval"'(x y)"
    @test jilEval"(append '(a) '(b c d))" == jilEval"'(a b c d)"
    @test jilEval"(append '(a (b)) '((c)))" == jilEval"'(a (b) (c))"
    @test jilEval"(append '(a b) '(c . d))" == jilEval"'(a b c . d)"
    @test jilEval"(append '() 'a)" == jilEval"'a"

    @test jilEval"(reverse '(a b c))" == jilEval"'(c b a)"
    @test jilEval"(reverse '(a (b c) d (e (f))))" == jilEval"'((e (f)) d (b c) a)"
    @test jilEval"(list-ref '(a b c d) 2)" == jilEval"'c"
    @test jilEval"(list-ref '(a b c d) (exact (round 1.8)))" == jilEval"'c"
    #@test jilEval"(let ((ls (list 'one 'two 'five!))) No mutable lists
    #                (list-set! ls 2 'three)
    #                ls)" == jilEval"'(one two three)"

    @test jilEval"(memq 'a '(a b c))" == jilEval"'(a b c)"
    @test jilEval"(memq 'b '(a b c))" == jilEval"'(b c)"
    @test jilEval"(memq 'a '(b c d))" == false
    # @test jilEval"(memq (list 'a) '(b (a) c))" == false
    @test jilEval"(member (list 'a) '(b (a) c))" == jilEval"'((a) c)"
    @test jilEval"""(member "B" '("a" "b" "c") string-ci=?)""" == jilEval"""'("b" "c")"""
    @test jilEval"(memq 101 '(100 101 102))" == jilEval"'(101 102)"
    @test jilEval"(memv 101 '(100 101 102))" == jilEval"'(101 102)"

    jilEval"(define e '((a 1) (b 2) (c 3)))"
    @test jilEval"(assq 'a e)" == jilEval"'(a 1)"
    @test jilEval"(assq 'b e)" == jilEval"'(b 2)"
    @test jilEval"(assq 'd e)" == false
    #@test jilEval"(assq (list 'a) '(((a)) ((b)) ((c))))" == false
    @test jilEval"(assoc (list 'a) '(((a)) ((b)) ((c))))" == jilEval"'((a))"
    @test jilEval"(assoc 2.0 '((1 1) (2 4) (3 9)) =)" == jilEval"'(2 4)"
    @test jilEval"(assq 5 '((2 3) (5 7) (11 13)))" == jilEval"'(5 7)"
    @test jilEval"(assv 5 '((2 3) (5 7) (11 13)))" == jilEval"'(5 7)"

    @test jilEval"(symbol? 'foo)" == true
    @test jilEval"(symbol? (car '(a b)))" == true
    @test jilEval"""(symbol? "bar")""" == false
    @test jilEval"(symbol? 'nil)" == true
    @test jilEval"(symbol? '())" == false
    @test jilEval"(symbol? false)" == false
    @test jilEval"""(string->symbol "mISSISSIppi")""" == jilEval"'mISSISSIppi"
    @test jilEval"""(eqv? 'bitBlt (string->symbol "bitBlt"))""" == true
    @test jilEval"(eqv? 'LollyPop (string->symbol (symbol->string 'LollyPop)))" == true
    @test jilEval"""(string=? "K. Harper, M.D." (symbol->string (string->symbol "K. Harper, M.D.")))""" == true
    # TO BE DONE
    #@test jilEval"(digit-value #\3)" == 3
    #@test jilEval"(digit-value #\x0664)" == 4
    #@test jilEval"(digit-value #\x0AE6)" == 0
    #@test jilEval"(digit-value #\x0EA6)" == false

    @test jilEval"(apply + (list 3 4))" == 7
    jilEval"(define compose (lambda (f g) (lambda args (f (apply g args)))))"
    @test jilEval"((compose sqrt *) 12 75)" == 30
    @test jilEval"(map cadr '((a b) (d e) (g h)))" == jilEval"'(b e h)"
    @test jilEval"(map (lambda (n) (expt n n)) '(1 2 3 4 5))" == jilEval"'(1 4 27 256 3125)"
    @test jilEval"(map + '(1 2 3) '(4 5 6 7))" == jilEval"'(5 7 9)"
    @test jilEval"(let ((count 0))
                    (map (lambda (ignored)
                           (set! count (+ count 1))
                    count)
                  '(a b)))" == jilEval"'(1 2)"

    @test jilEval"(vector 'a 'b 'c)" == jil"#(a b c)"
    @test jilEval"(vector-ref '#(1 1 2 3 5 8 13 21) 5)" == 8
    @test jilEval"(vector-ref '#(1 1 2 3 5 8 13 21) (exact (round (* 2 (acos -1)))))" == 13
    @test jilEval"""(let ((vec (vector 0 '(2 2 2 2) "Anna")))
                    (vector-set! vec 1 '("Sue" "Sue"))
                    vec)""" == jilEval"""#(0 ("Sue" "Sue") "Anna")"""
    #@test jilEval"""(vector-set! '#(0 1 2) 1 "doe")""" == error # Not because of the immutability but type-checking, instead.
    @test jilEval"(vector->list '#(dah dah didah))" == jilEval"'(dah dah didah)"
    @test jilEval"(vector->list '#(dah dah didah) 1 2)" == jilEval"'(dah)"
    @test jilEval"(list->vector '(dididit dah))" == jilEval"'#(dididit dah)"

    @test jilEval"""(string->vector "ABC")""" == jilEval"'#(#\A #\B #\C)"
    @test jilEval"(vector->string #(#\1 #\2 #\3))" == "123"
    @test jilEval"""(begin
                      (macro swap (x y)
                        `(let ((temp ,x))
                           (set! ,x ,y)
                           (set! ,y temp)))
                      (macro foo (a b)
                        (begin 
                          (swap a b)
                          `(list ,a ,b)))
                      (foo 1 2))""" == jilEval"'(2 1)"
#= Tests for syntax-rules; require Boot4.jil, which is not loaded yet.
  @test jilEval"""(let ((bind-to-zero 0))
                    (define-syntax bind-to-zero
                      (syntax-rules ()
                        [(_ id) (define id 0)]))
                    (bind-to-zero x)
                    x)""" == 0
  @test jilEval"""(let ([f (lambda (x) (+ x 1))])
                    (let-syntax ([f (syntax-rules ()
                                      [(_ x) x])]
                                 [g (syntax-rules ()
                                      [(_ x) (f x)])])
                      (list (f 1) (g 1))))""" == jilEval"'(1 2)"
  @test jilEval"""(let ([f (lambda (x) (+ x 1))])
                    (letrec-syntax ([f (syntax-rules ()
                                         [(_ x) x])]
                                    [g (syntax-rules ()
                                         [(_ x) (f x)])])
                      (list (f 1) (g 1))))""" == jilEval"'(1 1)"
  @test jilEval"""(let ()
                    (define even?
                      (lambda (x)
                        (or (= x 0) (odd? (- x 1)))))
                    (define-syntax odd?
                      (syntax-rules ()
                        [(_ x) (not (even? x))]))
                    (even? 10))""" == true

  @test jilEval"""(let ()
                    (define-syntax when
                      (syntax-rules ()
                        [(_ test body ...)
                         (if test
                           (begin body ...)
                           unspecified)]))
                    (define x 0)
                    (when (> 2 1)
                      (set! x 42))
                    x)""" == 42
  @test jilEval"""(let ()
                    (define-syntax unless
                      (syntax-rules ()
                        [(_ test body ...)
                         (if test
                           unspecified
                           (begin body ...))]))
                    (define x 0)
                    (unless (< 2 1)
                      (set! x 99))
                    x)""" == 99
  @test jilEval"""(let ()
                    (define-syntax inc!
                      (syntax-rules ()
                        [(_ var)
                         (set! var (+ var 1))]))
                    (define x 5)
                    (inc! x)
                    x)""" == 6
  @test jilEval"""(let ()
                    (define-syntax swap!
                      (syntax-rules ()
                        [(_ a b)
                         (let ((temp a))
                           (set! a b)
                           (set! b temp))]))
                    (define x 3)
                    (define y 4)
                    (swap! x y)
                    (list x y))""" == jilEval"'(4 3)"
  @test jilEval"""(let ()
                    (define-syntax inc-by!
                      (syntax-rules ()
                        [(_ var n)
                         (set! var (+ var n))]))
                    (define x 10)
                    (inc-by! x 5)
                    x)""" == 15
  @test jilEval"""(let ()
                    (define-syntax my-or
                      (syntax-rules ()
                        [(_ ) false]
                        [(_ test) test]
                        [(_ test rest ...)
                         (let ((result test))
                           (if result
                             result
                             (my-or rest ...)))]))
                    (my-or false false 3 false))""" == 3
=#
#=
  @test jilEval"""(let ()
                    (define p (cons 4 5))
                    (define-syntax p.car
                      (lambda (x)
                        (syntax-case x ()
                          [(_ . rest) #'((car p) . rest)]
                          [_  #'(car p)])))
                    p.car)""" == 4
  @test jilEval"""(let ()
                    (define p (cons 4 5))
                    (define-syntax p.car
                      (make-variable-transformer
                        (lambda (x)
                          (syntax-case x (set!)
                            [(set! _ e) #'(set-car! p e)]
                            [(_ . rest) #'((car p) . rest)]
                            [_  #'(car p)]))))
                    (set! p.car 15)
                    p)""" == jilEval"'(15 5)"
  @test jilEval"""(let ()
                    (define-syntax rec
                      (lambda (x)
                        (syntax-case x ()
                          [(_ x e)
                           (identifier? #'x)
                           #'(letrec ([x e]) x)])))
                    (map (rec fact
                           (lambda (n)
                             (if (= n 0)
                                 1
                                 (* n (fact (- n 1))))))
                         '(1 2 3 4 5)))""" == jilEval"'(1 2 6 24 120)"
=#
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
    let inner = getglobal(Main, :loctest_inner),
        middle = getglobal(Main, :loctest_middle),
        user = getglobal(Main, :loctest_user),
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
      let lam = getglobal(Main, :loctest_lam),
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
    @test include_string(Main, "mjf_twice(x) = 2x$(gap)(mjf_twice 21)$(ending)") == 42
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
    @test include_string(Main, "nat_f(x) = x\n(nat_f \"$accents\")\n(nat_f 42)") == 42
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
        include_string(Main, "a = 1\n(+ 1 2)\nb = )", "none")
      catch e
        e
      end))
  end
end

@testset "Backtrace scrubbing" begin
  let StackFrame = Base.StackTraces.StackFrame,
      jilframe = StackFrame(:head, Symbol(joinpath(JiL.jil_src_dir, "List.jl")), 69),
      userframe = StackFrame(:myfun, Symbol("prog.jil"), 12),
      lambdaframe = StackFrame(Symbol("myfun/lambda:5"), Symbol("prog.jil"), 6)
    # JiL-internal frames are dropped; the rest keep their order.
    let scrubbed = JiL.jil_scrub([jilframe, userframe, lambdaframe])
      @test [f.func for f in scrubbed] == [:myfun, Symbol("myfun/lambda:5")]
      @test [f.line for f in scrubbed] == [12, 6]
    end
    # An all-internal trace is shown unfiltered rather than empty.
    @test JiL.jil_scrub([jilframe]) == [jilframe]
  end
  @testset "Installation" begin
    let scrub(bt) = Base.invokelatest(Base.scrub_repl_backtrace, bt),
        bt = try error("a") catch; catch_backtrace() end,
        before = scrub(bt),
        jilframe = Base.StackTraces.StackFrame(:head, Symbol(joinpath(JiL.jil_src_dir, "List.jl")), 69)
      try
        for _ in 1:2
          install_jil_backtraces()
          @test scrub(bt) == JiL.jil_scrub(before)
          @test scrub([jilframe, before...]) == JiL.jil_scrub(before)
          @test isnothing(scrub(nothing))
          restore_julia_backtraces()
          @test scrub(bt) == before
          @test first(scrub([jilframe, before...])) == jilframe
        end
      finally
        restore_julia_backtraces()
      end
    end
  end
end

# Evaluates JiL text just like a file that starts with #lang:jil
eval_jil(text) = include_string(Main, "#lang:jil\n" * text, "none")
error_of(f) = try f(); nothing catch e; e isa LoadError ? e.error : e end

@testset "Parser hook" begin
  @testset "Line-initial parentheses inside Julia code" begin
    for eol in ["\n", "\r\n"]
      let eval_julia(lines...) = include_string(Main, join(lines, eol), "none")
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
    @test include_string(Main, "(def hook_g 2)\nα = hook_g\nβ = α") == 2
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
    @test error_of(() -> include_string(Main, "hook_c = )\n(+ 1 2)", "none")) isa Base.Meta.ParseError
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
    let parsed(text) = Meta.parseall(text; mod=Main, type=Base.Syntax),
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
        @test Core.eval(Main, :(import JiLNoPrecompile; JiLNoPrecompile.x)) == 1
      finally
        filter!(!=(dir), LOAD_PATH)
      end
    end
  end
end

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
  read_jil(text) = strip_sourced(JiL.lisp_read(text)[1])
  syntax_error(text) = try read_jil(text); nothing catch e; e end
  # What the REPL does with the text
  repl_input(text) = Base.parse_input_line(text, filename="REPL")
  # The forms, without their lines and the macro that JiL adds
  forms(text) =
    [Meta.isexpr(form, :macrocall) && form.args[1] === Symbol("@tojulia_toplevel_wrapper") ? strip_sourced(form.args[3]) : form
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
          e = try include_string(Main, text, "err.jl"); nothing catch e; e end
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
      @test error_of(() -> include_string(Main, "$name\"$text\"")).error isa Meta.ParseError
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
      @test Core.eval(Main, repl_input(text)) == 3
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
      @test read_jil("\"a\\\\$(eol)b\"") == "a\\$(eol)b"
      @test read_jil("\"a$(eol)b\"") == "a$(eol)b"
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

@testset "Compiler" begin
  @testset "Consing onto macro arguments" begin
    eval_jil("(macro sum-of (args) (cons '+ args))
              (macro sum-of-2 (args) `(+ ,@args))")
    @test eval_jil("(sum-of (1 2 3))") == 6
    @test eval_jil("(sum-of-2 (1 2 3))") == 6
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
    let eval_julia(text) = include_string(Main, text, "local.jl")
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
        @test include_string(Core.eval(Main, :(module $(gensym(:LocalForms)); using JiL; end)), text, "local.jl") == value
      end
      @test_throws "is not closed" eval_julia("f(x) = jilLocal\"(+ x\"")
      @test_throws "top level" eval_julia("f(x) = jilLocal\"(module m)\"")
      @test_throws "if requires 3 arguments" eval_julia("loc_x() = jilLocal\"(global (macro loc_mm (x) x)) (if)\"")
      # A form that fails defines nothing
      let scope = JiL.find_or_create_JiL_scope(Main)
        @test !haskey(scope.defs, :loc_mm) && isempty(scope.lifted_forms) && !isdefined(Main, :loc_mm)
      end
      # Without a file
      @test Core.eval(Main, Expr(:macrocall, Symbol("@jilLocal_str"), nothing, "(+ 1 2)")) == 3
      for (text, line) in ["loc_f(x) = jilLocal\"(sqrt (- x 100))\"" => 1,
                           "loc_f(x) =\n  jilLocal\"(def y x)\n(for (i (list y))\n (let* ((z i))\n(sqrt (- z 100))))\"" => 5]
        eval_julia(text)
        let frames = try Base.invokelatest(Main.loc_f, 1) catch; stacktrace(catch_backtrace()) end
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
        @test all(==(:var"user.jl"), files(macroexpand(Main, JiL.lang_parse(text, "user.jl", 1, 0, :all)[1].args[end])))
      end
      # The step of a do comes from the macro and not from the user.
      include_string(Main, "(def (loc_do)\n(do ((i 0 (+ i 'a)))\n((> i 3))\n(list i)\n(list i)))", "user.jl")
      let frames = try Base.invokelatest(Main.loc_do) catch; stacktrace(catch_backtrace()) end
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
    @test !isdefined(Main, Symbol("np-v"))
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
    let mod = Core.eval(Main, :(module TypesAndFields using JiL; end)),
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
    let mod = Core.eval(Main, :(module TypedGlobals using JiL; end)),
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
    # Anywhere inside the scope
    @test eval_jil("(macrolet ((tuple (x) `(list 'mac ,x))) (let ((x 1)) (define (f y) (tuple y)) (list (tuple x) (f 2))))") ==
          list(list(:mac, 1), list(:mac, 2))
    @test eval_jil("(let ((tuple (lambda (x) (list 'mine x)))) (global (define (special-form-next x) (tuple x))) (special-form-next 4))") ==
          list(:mine, 4)
    # And the ones that Julia only accepts at toplevel do the same in local scopes
    @test eval_jil("(let ((export (lambda (x) (* 2 x)))) (define (type x) (* 3 x)) (list (export 4) (type 4)))") == list(8, 12)
    let mod = Core.eval(Main, :(module RedefinedForms using JiL; tuple(x) = (:julia, x); end))
      @test include_string(mod, "(begin (define (vect x) (* 2 x)) (def a (vect 4)))
                                 (def b (vect 5)) (def (= a b) 'eq) (def (values x) (list 'v x))
                                 (list a b (= 1 1) (values 1) (tuple 3) (map = '(1) '(2)))") ==
            list(8, 10, :eq, list(:v, 1), (:julia, 3), list(:eq))
    end
    # The macros of JiL do not use the definition of the user
    let mod = Core.eval(Main, :(module RedefinedVect using JiL; vect(x, y) = [x, y]; end))
      @test include_string(mod, "(defclass Shape () ((name :initform 1 :reader shape-name) size)) (defclass Round (Shape) (x))
                                 (list (shape-name (new Round)) (vect 1 2))") == list(1, [1, 2])
      @test include_string(mod, "(let ((vect 3)) (defclass Local () (a (b :initform 2))) (list vect (. (new Local) b)))") == list(3, 2)
    end
    @test eval_jil("(list (= 1 1) (values 1 2) (vect 3) (tuple 4))") == list(true, (1, 2), [3], (4,))
  end
  @testset "Forms that fail define nothing" begin
    let mod = Core.eval(Main, :(module FailedForms using JiL; end)),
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
    let mod = Core.eval(Main, :(module OwnComparison using JiL; struct Size n end; Base.isless(a::Size, b::Size) = a.n < b.n; >(xs...) = length(xs); end))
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
      @test !occursin("Sourced", string(typeof(eval_jil(text)))) && !(first(eval_jil(text)) isa Sourced)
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
        Core.eval(Main, :(written_data = $(JiL.prepend(data, nil))))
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
      @test output("(begin (struct Shown x) (module-def JiL (display (:: s (. Main Shown))) (print \"<\" (. s x) \">\")) (display (list (Shown 1) (vector (Shown 2)))))") ==
            "(<1> #(<2>))"
      @test length(output("(display (list->vector (map (lambda (x) 1) (list (... (make-vector 200000 0))))))")) == 400_002
    end
    @test string(cons("a", 'b')) == "(\"a\" . 'b')" && string(cons(:a, cons(1, :b))) == "(a 1 . b)"
    @test string(list("a", 'b', :c, cons("d", 1), nil)) == "(\"a\" 'b' c (\"d\" . 1) ())"
  end
  @testset "All exported names are defined" begin
    @test filter(name -> !isdefined(JiL, name), names(JiL)) == []
  end
end

permutations_of_3((a, b, c)) = [[a, b, c], [a, c, b], [b, a, c], [b, c, a], [c, a, b], [c, b, a]]

@testset "Object system" begin
  @testset "Slot initforms" begin
    eval_jil("(defclass InitPoint () ((x :initform 1 :reader get-ix) (y :initform 2) z (w :initform 4)))
              (def init-point (new InitPoint))")
    @test [eval_jil("(slot_ref init-point '$s)") for s in ["x", "y", "w"]] == [1, 2, 4]
    @test eval_jil("(slot_ref init-point 'z)") === missing
    @test eval_jil("(get-ix init-point)") == 1
  end
  @testset "Class precedence list" begin
    eval_jil("(defclass CplBase () ()) (defclass CplDerived (CplBase) ())
              (defclass CplMixin () ()) (defclass CplBoth (CplMixin CplDerived) ())
              (defmethod cpl-who ((x Object)) 'object)
              (defmethod cpl-who ((x CplBase)) 'base)")
    @test eval_jil("(cpl-who (new CplBoth))") == :base
    @test JiL.class_cpl(Main.CplBoth) ==
          [Main.CplBoth, Main.CplMixin, Main.CplDerived, Main.CplBase, JiL.Object, JiL.Top]
    # The order of the superclasses is preserved in the subclasses.
    eval_jil("(defclass CplPrintable () ())
              (defclass CplWidget (CplMixin CplPrintable) ()) (defclass CplOther (CplMixin) ())
              (defclass CplButton (CplWidget CplOther) ())")
    @test JiL.class_cpl(Main.CplButton) ==
          [Main.CplButton, Main.CplWidget, Main.CplOther, Main.CplMixin, Main.CplPrintable, JiL.Object, JiL.Top]
    # Object and Top come last no matter what.
    for supers in [[], [JiL.Top], [JiL.Object, Main.CplBase]]
      let class = JiL.new_class(:c, supers, [])
        @test JiL.class_cpl(class)[end-1:end] == [JiL.Object, JiL.Top]
        @test JiL.class_of(JiL.new(class)) === class
      end
    end
    @test eval_jil("(defclass CplTwice (CplBase CplBase) ()) (cpl-who (new CplTwice))") == :base
    @test_throws "superclasses of CplBad" eval_jil("(defclass CplBad (CplBase CplDerived) ())")
  end
  @testset "Unspecialized parameters" begin
    eval_jil("(defclass SpecA () ()) (defclass SpecB () ())
              (defmethod spec-f (x (y SpecA)) 'second-is-a)
              (defmethod spec-f (x (y SpecB)) 'second-is-b)")
    @test eval_jil("(spec-f 1 (new SpecA))") == Symbol("second-is-a")
    @test eval_jil("(spec-f (new SpecA) (new SpecB))") == Symbol("second-is-b")
  end
  @testset "Methods with different numbers of parameters" begin
    eval_jil("(defmethod spec-n ((x SpecA)) 1)
              (defmethod spec-n ((x SpecA) (y SpecA)) 2)")
    @test eval_jil("(spec-n (new SpecA))") == 1
    @test eval_jil("(spec-n (new SpecA) (new SpecA))") == 2
  end
  @testset "Methods with fewer specializers than parameters" begin
    let a = JiL.new(Main.SpecA),
        generic = JiL.new_generic(:spec_g)
      JiL.add_method!(generic, JiL.new_method([Main.SpecA], (next, x, rest...) -> (:rest, length(rest))))
      @test generic(a, 1, 2) == (:rest, 2)
      JiL.add_method!(generic, JiL.new_method([Main.SpecA, Main.SpecA], (next, x, y) -> :two))
      @test generic(a, a) == :two
      @test generic(a, 1) == (:rest, 1)
      # Both have the same effective specializers, so the second replaces the first.
      JiL.add_method!(generic, JiL.new_method([Main.SpecA, JiL.Top], (next, x, y) -> :old))
      JiL.add_method!(generic, JiL.new_method([Main.SpecA], (next, x, y) -> :new))
      @test generic(a, 1) == :new
      # The parameter for the next method might have a type.
      JiL.add_method!(generic, JiL.new_method([Main.SpecB], (next::Function, x) -> :typed))
      @test generic(JiL.new(Main.SpecB)) == :typed
      # The specializers might be in any collection, e.g., a list.
      let generic = JiL.new_generic(:spec_h)
        JiL.add_method!(generic, JiL.new_method(list(Main.SpecA), (next, x, rest...) -> :rest))
        JiL.add_method!(generic, JiL.new_method((Main.SpecA,), (next, x) -> :one))
        @test generic(a) == :one
      end
      JiL.add_method!(JiL.print_object, JiL.new_method([Main.SpecB], (next, obj, io) -> print(io, "<my B>")))
      @test string(JiL.new(Main.SpecB)) == "<my B>"
      @test startswith(string(a), "<SpecA")
    end
  end
  @testset "Redeclared slots" begin
    eval_jil("(defclass RedA () ((a :initform 1) (b :initform 2) c))
              (defclass RedB (RedA) ((a :initform 10) b (c :initform 30)))
              (defclass RedMixin () ((b :initform 20) d))
              (defclass RedC (RedMixin RedB) (d))
              (defclass RedD (RedA) ((a :initform missing)))")
    let slots(class) = let object = JiL.new(class); [s => JiL.slot_ref(object, s) for s in JiL.class_slots(class)] end
      @test isequal(slots(Main.RedA), [:a => 1, :b => 2, :c => missing])
      # b has no initform there, so it is inherited
      @test isequal(slots(Main.RedB), [:a => 10, :b => 2, :c => 30])
      @test isequal(slots(Main.RedC), [:d => missing, :b => 20, :a => 10, :c => 30])
      # An explicit missing is not the same as no initform
      @test isequal(slots(Main.RedD), [:a => missing, :b => 2, :c => missing])
    end
    @test JiL.class_slots(JiL.Callable) == JiL.class_slots(JiL.Class)
  end
  @testset "Properties of random class hierarchies" begin
    let next = Ref(12345),
        random(n) = (next[] = mod(next[] * 1103515245 + 12345, 2^31); mod(next[] >> 8, n) + 1), # reproducible
        subset(xs) = [x for x in xs if random(3) == 1]
      for _ in 1:20
        let classes = foldl(1:8, init=[]) do classes, i
              try
                # The most recent first, as a class cannot precede its subclasses
                [JiL.new_class(Symbol(:Random, i), subset(classes), [Symbol(:s, random(5)) for _ in 1:random(3)] |> unique); classes]
              catch e # Some orders are inconsistent
                @test occursin("inconsistent precedences", e.msg)
                classes
              end
            end
          for class in classes
            let cpl = JiL.class_cpl(class),
                position(c) = findfirst(==(c), cpl)
              @test allunique(cpl) && cpl[1] === class && cpl[end-1:end] == [JiL.Object, JiL.Top]
              @test all(c -> all(super -> position(c) < position(super), JiL.class_direct_superclasses(c)), cpl)
              @test allunique(JiL.class_slots(class))
              @test Set(JiL.class_slots(class)) == Set(vcat(map(JiL.class_direct_slots, cpl)...))
              @test length(JiL.instance_slots(JiL.new(class))) == length(JiL.class_slots(class))
              # The method of the first class of the list is the one that is called, and then the others follow
              let generic = JiL.new_generic(:who)
                for c in classes
                  JiL.add_method!(generic, JiL.new_method([c], (next, x) -> [c; next()]))
                end
                JiL.add_method!(generic, JiL.new_method([JiL.Object], (next, x) -> []))
                for _ in 1:2 # computed and then remembered
                  @test generic(JiL.new(class)) == filter(in(classes), cpl)
                end
              end
            end
          end
        end
      end
    end
  end
  @testset "Roles of the methods" begin
    eval_jil("(defclass RoleA () ()) (defclass RoleB (RoleA) ())
              (def role-log (vect))
              (def (role-note x) (push! role-log x))
              (defmethod role-f :after ((x RoleA)) (role-note 'after-a))
              (defmethod role-f :before ((x RoleB)) (role-note 'before-b))
              (defmethod role-f :after ((x RoleB)) (role-note 'after-b))
              (defmethod role-f ((x RoleA)) (role-note 'a) 'result-a)
              (defmethod role-f :before ((x RoleA)) (role-note 'before-a))
              (defmethod role-f :primary ((x RoleB)) (role-note 'b) (list 'result-b (call_next_method)))")
    @test eval_jil("(role-f (new RoleB))") == eval_jil("'(result-b result-a)")
    @test string.(Main.var"role-log") == ["before-b", "before-a", "b", "a", "after-a", "after-b"]
    @test eval_jil("(begin (empty! role-log) (role-f (new RoleA)))") === Symbol("result-a")
    @test string.(Main.var"role-log") == ["before-a", "a", "after-a"]
    @test sort(JiL.method_role.(JiL.generic_methods(Main.var"role-f"))) == [:after, :after, :before, :before, :primary, :primary]
    # Defining a method again only replaces the one with the same role
    eval_jil("(defmethod role-f :before ((x RoleA)) (role-note 'new))")
    @test eval_jil("(begin (empty! role-log) (role-f (new RoleA)) (string (first role-log)))") == "new"
    @test_throws "No applicable primary method for function role-g" eval_jil(
      "(defmethod role-g :before ((x RoleA)) 1) (role-g (new RoleA))")
    @test_throws "No next method" eval_jil(
      "(defmethod role-h :before ((x RoleA)) (call_next_method)) (defmethod role-h ((x RoleA)) 1) (role-h (new RoleA))")
    @test occursin("Unknown role around",
                   sprint(showerror, error_of(() -> include_string(Main, "@defmethod around role_i(x) = 1"))))
    for role in (":around", ":After", "before", "around")
      @test occursin("Unknown role $role in the definition of a method of role-i",
                     sprint(showerror, error_of(() -> eval_jil("(defmethod role-i $role ((x RoleA)) 1)"))))
    end
    @test_throws "Unknown method role" JiL.new_method([], (next, x) -> x, :around)
    # The same, in Julia
    include_string(Main, "@defmethod role_j(x::RoleA) = push!(var\"role-log\", 1)
                          @defmethod after role_j(x::RoleA) = push!(var\"role-log\", 2)
                          empty!(var\"role-log\"); role_j(new(RoleB))")
    @test Main.var"role-log" == [1, 2]
  end
  @testset "Kinds of parameters" begin
    eval_jil("(defclass ParamA () ())")
    for (definition, results) in ["(defmethod param-f ((x ParamA) (kw y 5)) (list 1 y))" => ["1 5", "1 2", nothing],
                                  "(defmethod param-f ((x ParamA) (... r)) (cons 1 r))" => ["1", "1 2", "1 2 3"],
                                  "(defmethod param-f ((x ParamA) . r) (cons 1 r))" => ["1", "1 2", "1 2 3"],
                                  "(defmethod param-f (x y . r) (cons 1 (cons y r)))" => [nothing, "1 2", "1 2 3"]]
      eval_jil("(def param-f 0) $definition")
      for (args, result) in zip(["", "2", "2 3"], results)
        isnothing(result) ?
          (@test_throws "No applicable method for function param-f" eval_jil("(param-f (new ParamA) $args)")) :
          (@test eval_jil("(param-f (new ParamA) $args)") == eval_jil("'($result)"))
      end
    end
    @test eval_jil("(defmethod param-g () 0) (defmethod param-g r (length r)) (list (param-g) (param-g 1 2))") == list(0, 2)
    # The method that accepts fewer arguments is more specific
    for order in permutations_of_3(["@defmethod param_h(x) = :one", "@defmethod param_h(x, y) = :two", "@defmethod param_h(x, r...) = :rest"])
      @test include_string(Main, "param_h = nothing; $(join(order, "; ")); (param_h(1), param_h(1, 2), param_h(1, 2, 3))") == (:one, :two, :rest)
    end
    for (params, message) in ["x::ParamA; k=1" => "cannot have keyword parameters",
                              "x::ParamA, y::ParamA=1" => "Unsupported parameter y::ParamA=1",
                              "x::ParamA, y::ParamA..." => "Unsupported parameter",
                              "(x, y)" => "Unsupported parameter (x, y)"]
      @test occursin(message, sprint(showerror, error_of(() -> include_string(Main, "@defmethod param_i($params) = 1"))))
    end
    # The other methods do not change the order
    @test include_string(Main, "@defmethod param_k(x::ParamA) = :one; @defmethod before param_k(x::ParamA) = 0
                                @defmethod param_k(x::ParamA, y=1) = :two; param_k(new(ParamA))") == :one
    # Names that have a special meaning in lists of parameters
    @test eval_jil("(defmethod param-l ((kw ParamA) (parameters ParamA) (kw kw2 3)) kw2) (param-l (new ParamA) (new ParamA))") == 3
    # A rest parameter might have the name of a role
    @test eval_jil("(defmethod param-m before before) (param-m 1 2)") == list(1, 2)
    # Several forms in the body, including definitions
    @test eval_jil("(defmethod param-j ((x ParamA)) (define y 1) (set! y (+ y 1)) (list y)) (param-j (new ParamA))") == list(2)
  end
  @testset "Invalid definitions" begin
    @test_throws "cannot be specialized on Int64" include_string(Main, "@defmethod invalid_f(x::Int) = 1")
    @test_throws "cannot be specialized on 1" JiL.new_method([1], (next, x) -> 1)
    # In another module, because Julia functions are constants
    let mod = Core.eval(Main, :(module InvalidDefinitions using JiL; julia_f(x) = x; end))
      @test_throws "julia_f is already a function" include_string(mod, "@defmethod julia_f(x) = 1")
      @test_throws "not a generic function" include_string(mod, "@defclass(C, [], []); @defmethod C(x) = 1")
    end
    @test_throws "not a generic function" JiL.add_method!(sin, JiL.new_method([], (next, x) -> 1))
    for signature in ("invalid_g(x)::Int", "invalid_g(x) where T")
      @test occursin("Unsupported definition of a method: invalid_g(x)",
                     sprint(showerror, error_of(() -> include_string(Main, "@defmethod $signature = 1"))))
    end
    @test occursin("Invalid class name", sprint(showerror, error_of(() -> include_string(Main, "@defclass(Main.C, [], [])"))))
    for (combination, text) in ["and" => "@defgeneric invalid_g(x) and", "or" => "@defgeneric invalid_g(x) or"]
      @test occursin("combination $combination is not supported", sprint(showerror, error_of(() -> include_string(Main, text))))
    end
    @test occursin("combination and is not supported", sprint(showerror, error_of(() -> eval_jil("(defgeneric invalid-g (x) and)"))))
    @test occursin("Unknown option", sprint(showerror, error_of(() -> include_string(Main, "@defclass(InvalidC, [], [[a, other=1]])"))))
  end
  @testset "Errors about any instance" begin
    let class = JiL.new_class(:Described, [], [:a]),
        generic = JiL.new_generic(:described_f)
      JiL.add_method!(generic, JiL.new_method([Main.ParamA], (next, x) -> 1))
      @test_throws "function described_f with arguments (<Described>)" generic(JiL.new(class))
      @test_throws "function described_f with arguments (1, <Class Described>, <GenericFunction described_f>)" generic(1, class, generic)
      @test_throws "No slot b in instances of <Class Described>" JiL.new(class).b
      # Even when the instance cannot be printed
      JiL.add_method!(JiL.print_object, JiL.new_method([class], (next, x, io) -> error("unprintable")))
      @test_throws "with arguments (<Described>)" generic(JiL.new(class))
    end
  end
  @testset "Copies" begin
    eval_jil("(defclass Copied () (a self))")
    let original = JiL.new(Main.Copied, a=[1, 2], self=Main.Copied)
      original.self = original
      let copy = deepcopy(original)
        @test copy !== original && copy.self === copy
        @test JiL.class_of(copy) === Main.Copied
        @test copy.a == [1, 2] && copy.a !== original.a
      end
      # Classes and functions are the same
      @test deepcopy([Main.Copied, JiL.print_object, original])[1:2] == [Main.Copied, JiL.print_object]
    end
  end
  @testset "Macros only depend on the names of the user" begin
    let mod = Core.eval(Main, :(module OnlyImports import JiL; end))
      @test include_string(mod, "JiL.@defclass(C, [], [a=1, [b, initform=2, reader=get_b, writer=set_b]])
                                 JiL.@defgeneric f(x)
                                 JiL.@defmethod f(x::C) = (x.a, get_b(x))
                                 JiL.@defmethod JiL.print_object(x::C, io) = print(io, \"only imports\")
                                 set_b(JiL.new(C), 3)
                                 (f(JiL.new(C)), string(JiL.new(C)))") == ((1, 2), "only imports")
    end
    # In the macros of the user
    let mod = Core.eval(Main, :(module UserMacros using JiL; end))
      @test include_string(mod, "macro define_all(c, f, g)
                                   :(@defclass(\$(esc(c)), [], [a, b=2]); @defgeneric \$(esc(f))(x);
                                     @defmethod \$(esc(f))(x::\$(esc(c))) = x.b; @defmethod \$(esc(g))(x) = 1)
                                 end
                                 @define_all C f g
                                 (f(new(C)), g(1), string(C))") == (2, 1, "<Class C>")
      # Any part might be escaped, also by several macros
      @test include_string(mod, "macro inner(name, supers, slots)
                                   :(@defclass(\$(esc(name)), \$(esc(supers)), \$(esc(slots))))
                                 end
                                 macro outer(name, supers, slots)
                                   :(@inner \$(esc(name)) \$(esc(supers)) \$(esc(slots)))
                                 end
                                 macro method(form) :(@defmethod \$(esc(form))) end
                                 macro with_body(f, c, body) :(@defmethod \$(esc(f))(x::\$(esc(c))) = \$(esc(body))) end
                                 @outer D [C] [d=4, [e, initform=5, reader=get_e]]
                                 @method h(x::C, y=1, r...) = (y, r)
                                 @method k(x::C, y) = [y]
                                 macro traced(role, f, c, body)
                                   :(@defmethod \$(esc(role)) \$(esc(f))(x::\$(esc(c)), \$(esc(:y))) =
                                       begin push!(\$(esc(:trace)), 1); \$(esc(body)) end)
                                 end
                                 trace = []
                                 @traced primary k D [y; call_next_method()]
                                 @traced before k C 0
                                 @with_body f D (x = 3; (x, call_next_method()))
                                 (string(D), get_e(new(D)), h(new(D)), h(new(D), 2, 3), f(new(D)), k(new(D), 7), length(trace))") ==
            ("<Class D>", 5, (1, ()), (2, (3,)), (3, 2), [7, 7], 2)
    end
    let mod = Core.eval(Main, :(module OtherNames using JiL; end))
      @test include_string(mod, "@defclass(Base1, [], [a=1])
                                 new = Class = Object = Top = MultiMethod = add_method! = slot_ref = 3
                                 @defclass(C, [Base1], [[b, initform=new, reader=get_b]])
                                 @defgeneric f(x)
                                 @defmethod f(x::C, y) = (x.a, get_b(x), call_next_method())
                                 @defmethod f(x, y) = y
                                 f(JiL.new(C), 5)") == (1, 3, 5)
    end
  end
  @testset "Repeated definitions" begin
    eval_jil("(defclass RepA () ((x :initform 1))) (defclass RepB (RepA) ())
              (defmethod rep-f ((x RepA)) 'a) (def rep-old (new RepB))")
    let (a, b, f) = (Main.RepA, Main.RepB, Main.var"rep-f")
      # The same superclasses and slots
      @test_logs eval_jil("(defclass RepA () ((x :initform 2))) (defclass RepB (RepA) ()) (defgeneric rep-f (x))")
      @test (Main.RepA, Main.RepB, Main.var"rep-f") == (a, b, f)
      @test eval_jil("(list (rep-f rep-old) (rep-f (new RepB)) (. (new RepB) x) (. rep-old x))") == list(:a, :a, 2, 1)
      eval_jil("(defmethod rep-f ((x RepA)) 'new)")
      @test length(JiL.generic_methods(f)) == 1
      # Other slots
      @test_logs (:warn, r"class RepA was redefined") eval_jil("(defclass RepA () (x y))")
      @test Main.RepA !== a
      @test eval_jil("(rep-f rep-old)") == :new
      @test_throws "No applicable method" eval_jil("(rep-f (new RepA))")
    end
    # The generic function of another module is not reused by an explicit definition
    let mod = Core.eval(Main, :(module RepeatedGeneric using JiL; end))
      @test include_string(mod, "@defgeneric print_object(x); (print_object === JiL.print_object, length(print_object.methods))") == (false, 0)
    end
    @test eval_jil("(let ((rep-g 1)) (let () (defgeneric rep-g (x)) (defmethod rep-g (x) x) (defgeneric rep-g (x)) (rep-g 3)))") == 3
  end
  @testset "Definitions in local scopes" begin
    let mod = Core.eval(Main, :(module LocalMethods using JiL; end))
      @test include_string(mod, "@defclass(A, [], []); @defclass(B, [A], []); @defmethod f(x::A) = 0
                                 add() = @defmethod f(x::B) = (1, call_next_method())
                                 add()
                                 let n = 5; @defmethod f(x::A, y) = n end
                                 let; @defmethod print_object(x::A, io) = print(io, \"local\") end
                                 (f(new(B)), f(new(A), 1), string(new(A)))") == ((1, 0), 5, "local")
      # Julia does not warn about an ambiguous assignment in the loops of a file
      @test_logs include_string(mod, "for (C, i) in ((A, 1), (B, 2)); @defmethod f(x::C, y, z) = i end")
      @test include_string(mod, "[f(new(A), 0, 0), f(new(B), 0, 0)]") == [1, 2]
      # New names are local, as in the definition of a function
      @test include_string(mod, "let; @defmethod g(x) = x; g(1) end, @isdefined(g)") == (1, false)
    end
  end
  @testset "Instances as Julia values" begin
    let object = JiL.new(Main.Copied)
      @test propertynames(object) == (:a, :self)
      @test hasproperty(object, :a) && !hasproperty(object, :func)
    end
    let method = JiL.new_method([Main.Copied], (next, x) -> 1)
      @test string(method) == "<MultiMethod (Copied)>"
      JiL.add_method!(JiL.new_generic(:shown_f), method)
      @test string(method) == "<MultiMethod shown_f(Copied)>"
    end
  end
  @testset "Metaobject protocol" begin
    include_string(Main, """
      @defclass(ProtoA, [], []); @defclass(ProtoB, [ProtoA], [])
      @defclass(CountingFunction, [GenericFunction], [calls=0], metaclass=Callable)
      @defmethod compute_apply_methods(generic::CountingFunction) =
        let apply = call_next_method()
          (methods, args) -> (generic.calls += 1; apply(methods, args))
        end
      proto_f = new(CountingFunction, name=:proto_f)
      @defmethod proto_f(x::ProtoA) = :a
      @defmethod proto_f(x::ProtoB) = (:b, call_next_method())
      # The order depends on the arguments, and not just on their classes
      @defclass(ReversibleFunction, [GenericFunction], [], metaclass=Callable)
      @defmethod compute_is_method_more_specific(generic::ReversibleFunction) =
        let normal = call_next_method()
          (m1, m2, args) -> normal(m1, m2, args) != args[2]
        end
      proto_g = new(ReversibleFunction, name=:proto_g)
      @defmethod proto_g(x::ProtoA, reversed) = :a
      @defmethod proto_g(x::ProtoB, reversed) = :b
      # A class that counts its instances
      @defclass(CountingClass, [Class], [count=0])
      @defmethod allocate_instance(class::CountingClass) = (class.count += 1; call_next_method())
      @defclass(ProtoCounted, [ProtoA], [a=1], metaclass=CountingClass)""")
    let b = JiL.new(Main.ProtoB)
      @test [Main.proto_f(b) for _ in 1:3] == fill((:b, :a), 3)
      @test Main.proto_f.calls == 3
      @test [Main.proto_g(b, r) for r in (false, true, false)] == [:b, :a, :b]
    end
    @test [JiL.new(Main.ProtoCounted).a for _ in 1:3] == [1, 1, 1]
    @test Main.ProtoCounted.count == 3
    # The parts of the protocol might be combined in another way
    include_string(Main, """
      @defclass(ComposedFunction, [GenericFunction], [], metaclass=Callable)
      @defmethod compute_apply_generic(generic::ComposedFunction) =
        (args...) -> compute_apply_methods(generic)(compute_methods(generic)(args), args)
      proto_i = new(ComposedFunction, name=:proto_i)
      @defmethod proto_i(x::ProtoA) = :a""")
    @test Main.proto_i(JiL.new(Main.ProtoB)) == :a
    @test_throws "No applicable method for function proto_i with arguments (1)" Main.proto_i(1)
    # Any collection is accepted in the creation of a class
    @test eval_jil("(let ((class (new-class 'FromLists (list ProtoA) (list 'x 'y)))) (. (new class (kw y 3)) y))") == 3
    # Functions that were already called see the changes in the protocol
    include_string(Main, "
      @defclass(LateFunction, [GenericFunction], [], metaclass=Callable)
      late_f = new(LateFunction, name=:late_f); @defmethod late_f(x) = x")
    @test [Main.late_f(i) for i in 1:2] == [1, 2]
    include_string(Main, "@defmethod compute_apply_methods(generic::LateFunction) = (methods, args) -> :late")
    @test Main.late_f(1) == :late
    # An extension is always called, even when it had the default result
    include_string(Main, """
      const proto_tracing = Ref(false)
      @defclass(TracedFunction, [GenericFunction], [calls=0], metaclass=Callable)
      @defmethod compute_methods(generic::TracedFunction) = (generic.calls += 1; call_next_method())
      @defmethod compute_apply_methods(generic::TracedFunction) =
        proto_tracing[] ? (methods, args) -> :traced : call_next_method()
      @defmethod JiL.no_applicable_method(generic::TracedFunction, args) = :default
      proto_h = new(TracedFunction, name=:proto_h)
      @defmethod proto_h(x::ProtoA) = :a""")
    let a = JiL.new(Main.ProtoA)
      @test [Main.proto_h(a), Main.proto_h(a), Main.proto_h(1)] == [:a, :a, :default]
      @test Main.proto_h.calls == 3
      Main.proto_tracing[] = true
      @test Main.proto_h(a) == :traced
    end
  end
  @testset "Remembered methods" begin
    let generic = JiL.new_generic(:memory_f),
        add(specializers, procedure) = JiL.add_method!(generic, JiL.new_method(specializers, procedure)),
        (a, b) = (JiL.new(Main.ProtoA), JiL.new(Main.ProtoB))
      add([], (next, x) -> :top)
      @test (generic(a), generic(b), generic(1)) == (:top, :top, :top)
      add([Main.ProtoA], (next, x) -> (:a, next()))
      @test (generic(a), generic(b), generic(1)) == ((:a, :top), (:a, :top), :top)
      add([Main.ProtoB], (next, x) -> (:b, next()))
      @test (generic(a), generic(b), generic(1)) == ((:a, :top), (:b, (:a, :top)), :top)
      # When the Julia types also matter
      add([Main.ProtoB], (next, x, y::Int) -> :int)
      @test generic(b, 1) == :int
      @test_throws "No applicable method" generic(b, "a")
      @test generic(b, 1) == :int
    end
    # A Julia function might have new methods
    let generic = JiL.new_generic(:memory_g)
      include_string(Main, "memory_g_method(next, x) = 1")
      JiL.add_method!(generic, JiL.new_method([], (next, x...) -> 0))
      JiL.add_method!(generic, JiL.new_method([JiL.Top], Main.memory_g_method))
      @test (generic(1), generic(1, 2)) == (1, 0)
      include_string(Main, "memory_g_method(next, x, y) = 2")
      @test Base.invokelatest(generic, 1, 2) == 2
    end
    # A generated function, where Julia does not allow reflection
    include_string(Main, """
      const memory_b = new(ProtoB)
      @defmethod memory_e(x::ProtoA) = 1
      @defmethod memory_e(x::ProtoB) = 1 + call_next_method()
      @generated memory_generated(x) = memory_e(memory_b)""")
    @test Main.memory_generated(1) == 2
    # It uses the methods that existed when it was defined, as in Julia
    include_string(Main, "@defclass(MemoryG, [ProtoB], []); const memory_g_b = new(MemoryG)")
    include_string(Main, "@generated memory_generated2(x) = memory_e(memory_g_b)")
    include_string(Main, "@defmethod memory_e(x::MemoryG) = 3")
    @test Main.memory_e(Main.memory_g_b) == 3
    @test Main.memory_generated2(1) == 2
    # Many combinations of classes: copying the table for each one would take tens of times longer
    let generic = JiL.new_generic(:memory_c),
        instances = [JiL.new(JiL.new_class(Symbol(:Combined, i), [Main.ProtoA], [])) for i in 1:150]
      JiL.add_method!(generic, JiL.new_method([Main.ProtoA, Main.ProtoA], (next, x, y) -> 1))
      generic(instances[1], instances[1])
      let (total, seconds) = @timed sum(generic(x, y) for x in instances, y in instances)
        @test total == 150^2
        @test seconds < 5
      end
    end
    # The methods might be removed
    let generic = JiL.new_generic(:memory_r), b = JiL.new(Main.ProtoB)
      JiL.add_method!(generic, JiL.new_method([Main.ProtoA], (next, x) -> :a))
      for remove in [() -> generic.methods = filter(m -> JiL.method_specializers(m) != [Main.ProtoB], generic.methods),
                     () -> popfirst!(generic.methods)]
        JiL.add_method!(generic, JiL.new_method([Main.ProtoB], (next, x) -> :b))
        @test generic(b) == :b
        remove()
        @test generic(b) == :a
      end
    end
    # Code that started before the definition of a method
    include_string(Main, "@defmethod memory_w(x::ProtoA) = :a")
    let b = JiL.new(Main.ProtoB), start = Channel(0), results = Channel(1),
        task = @async(for _ in start put!(results, Main.memory_w(b)) end)
      put!(start, 1)
      @test take!(results) == :a
      include_string(Main, "@defmethod memory_w(x::ProtoB) = :b")
      put!(start, 1)
      @test take!(results) == :b
      @test Main.memory_w(b) == :b
      include_string(Main, "@defmethod memory_w(x::ProtoB) = :new")
      @test Main.memory_w(b) == :new
      put!(start, 1)
      @test take!(results) == :new
      close(start)
    end
    # Several threads
    let generic = JiL.new_generic(:memory_h),
        classes = [JiL.new_class(Symbol(:Memory, i), [], []) for i in 1:20]
      for (i, class) in enumerate(classes)
        JiL.add_method!(generic, JiL.new_method([class], (next, x) -> i))
      end
      let tasks = [Threads.@spawn(all(generic(JiL.new(classes[i])) == i for i in circshift(repeat(1:20, 20), t))) for t in 1:16]
        @test all(fetch, tasks)
      end
    end
    # Computing the methods takes thousands of bytes
    let generic = JiL.new_generic(:memory_i), b = JiL.new(Main.ProtoB)
      JiL.add_method!(generic, JiL.new_method([Main.ProtoA], (next, x) -> 1))
      @test (generic(b); generic(b); @allocated(generic(b))) < 1000
    end
  end
  @testset "No debugging output" begin
    @test mktemp() do path, io
      redirect_stdout(() -> eval_jil("(defclass QuietClass () ((a :initform 1)))"), io)
      close(io)
      read(path, String)
    end == ""
  end
  @test occursin("Unknown slot option :foo",
                 sprint(showerror, error_of(() -> eval_jil("(defclass BadSlot () ((a :foo 1)))"))))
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
          let mod = Core.eval(Main, :(module $(gensym(:Shared)) using JiL end))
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

@testset "Modules" begin
  @testset "JiL macros in modules" begin
    Core.eval(Main, :(module MacroUser
                        using JiL
                        include_string(MacroUser, """#lang:jil
                          (define (sign x) (cond ((< x 0) -1) ((> x 0) 1) (else 0)))
                          (def signs (map sign '(-5 0 5)))""")
                      end))
    @test Main.MacroUser.signs == list(-1, 0, 1)
    @test eval_jil("(module JiLModule
                      (export jm-inc jm-f)
                      (macro jm-inc (x) `(+ ,x 1))
                      (define (jm-f x) (when (> x 0) (jm-inc x)))
                      (def jm-hidden (jm-f 1)))
                    (. JiLModule jm-hidden)") == 2
    @test eval_jil("(module JiLEmpty) (nameof JiLEmpty)") == :JiLEmpty
    @test eval_jil("(module JiLOuter (module Inner (export in-m) (macro in-m () 42)) (using .Inner) (def x (in-m))) (. JiLOuter x)") == 42
    @test eval_jil("(module JiLSymbolMacros (export sm-a sm-b) (symbol-macro sm-a 1) (try (symbol-macro sm-b 2) e e))
                    (using .JiLSymbolMacros)
                    (list sm-a sm-b)") == list(1, 2)
    # Errors in a module are located in the form that caused them
    let trace = try
          include_string(Main, "(module JiLBroken\n  (def a 1)\n  (def b\n    (car 1)))", "broken.jil")
        catch
          stacktrace(catch_backtrace())
        end
      @test any(frame -> endswith(String(frame.file), "broken.jil") && frame.line in 3:4, trace)
    end
  end
  @testset "Using modules" begin
    # In JiL and in Julia, entirely, selectively, and with other names
    let use(using_form, name="jm-inc") =
          let mod = Core.eval(Main, :(module $(gensym(:Use)) using JiL end))
            include_string(mod, "$using_form\n($name 5)\n")
          end
      @test use("(using Main.JiLModule)") == 6
      @test use("using Main.JiLModule") == 6
      @test use("using Main.JiLModule: var\"jm-inc\"") == 6
      @test use("import Main.JiLModule: var\"jm-inc\"") == 6
      @test use("import Main.JiLModule: var\"jm-inc\" as inc", "inc") == 6
      @test error_of(() -> use("import Main.JiLModule")) isa UndefVarError
    end
    @test eval_jil("(using Dates LinearAlgebra) (string (Day 1))") == "1 day"
    @test error_of(() -> eval_jil("(using NoSuchPackageForJiL)")) isa ArgumentError
  end
  @testset "JiL macros and other definitions" begin
    # LinearAlgebra exports a function cond
    Core.eval(Main, :(module UsesCond
                        using JiL, LinearAlgebra
                        condition = cond([1 0; 0 1])
                        include_string(UsesCond, "(def x (cond (false 1) (else 2)))")
                      end))
    @test (Main.UsesCond.condition, Main.UsesCond.x) == (1.0, 2)
    # But explicit imports and definitions are respected
    Core.eval(Main, :(module ImportsCond
                        using JiL
                        using LinearAlgebra: cond
                        when(x) = 10x
                        include_string(ImportsCond, "(def x (+ (cond (julia \"[1.0 0.0; 0.0 1.0]\")) (when 1)))")
                      end))
    @test Main.ImportsCond.x == 11.0
    # and do not affect the other macros of JiL
    @test include_string(Main.ImportsCond, "(case 2 ((1) 'a) (else 'b))") == :b
    @test include_string(Main.ImportsCond, "(guard (e (true 'handled)) (error \"a\"))") == :handled
    Core.eval(Main, :(module UsesScopedValues using JiL, Base.ScopedValues end))
    @test include_string(Main.UsesScopedValues,
                         "(def p (ThreadLocalParameter 1)) (list (parameterize ((p 2)) (p)) (p))") == list(2, 1)
  end
  @testset "Modules do not affect each other" begin
    @test JiL.find_or_create_JiL_scope(Main) !== JiL.JiL_scope
    eval_jil("(module Redefines (def case 3) (def y case))")
    @test Main.Redefines.y == 3
    @test eval_jil("(case 1 ((1) 'a) (else 'b))") == :a
    @test eval_jil("(module AfterRedefines (def x (case 1 ((1) 'a) (else 'b)))) (. AfterRedefines x)") == :a
  end
  @testset "Hints only mention JiL functions" begin
    let message(f) = Base.invokelatest(sprint, showerror, error_of(f))
      @test !occursin("In JiL syntax", message(() -> floor("a")))
      @test occursin("In JiL syntax", message(() -> eval_jil("(define (hinted x y) x) (hinted 1)")))
    end
  end
end

@testset "Packages" begin
  mktempdir() do dir
    let package(name, code) =
          let src = mkpath(joinpath(dir, "packages", name, "src"))
            write(joinpath(src, "$name.jl"), "module $name\nusing JiL\ninclude(\"code.jil\")\nend\n")
            write(joinpath(src, "code.jil"), "#lang:jil\n" * code)
          end,
        separator = Sys.iswindows() ? ";" : ":"
      package("JiLTestLib", "
        (export lib-twice lib-sign lib-describe)
        (defmethod lib-describe (x) 'lib)
        (defclass LibPoint () ())
        (defmethod print_object ((p LibPoint) io) (print io \"old\"))
        (defmacro (lib-twice x) `(* 2 ,x))
        (define (lib-sign x) (cond ((< x 0) 'negative) (else 'other)))")
      package("JiLTestApp", "
        (using JiL)
        (using JiLTestLib)
        (define (app x) (when (> x 0) (let ((y (lib-twice x))) (macrolet ((q (z) `(+ ,z 1))) (q y)))))
        (define (app-round x) (define r (round x)) (+ r 1))
        (defclass AppPoint () ((x :initform 1 :reader app-x)))
        ;; The first two are functions from other packages
        (defmethod print_object ((p AppPoint) io) (print io \"AppPoint\"))
        (defmethod lib-describe ((p AppPoint)) (list 'app (call_next_method)))
        (defmethod app-describe ((p AppPoint)) (lib-describe p))
        (defmethod print_object ((p (. JiLTestLib LibPoint)) io) (print io \"new\"))
        (app-describe (new AppPoint))")
      # The depot is temporary, to not leave the precompiled packages behind.
      let script = "using JiL, JiLTestApp\n" *
                   "(print (list ((. JiLTestApp app) 5) ((. JiLTestApp app-round) 2.7) (cond (false 1) (else 2))))\n" *
                   "(using JiLTestLib)\n(let ((p (new (. JiLTestApp AppPoint)))) (print (list p (lib-describe p) ((. JiLTestApp app-describe) p) (new (. JiLTestLib LibPoint)))))",
          path = joinpath(dir, "script.jl"),
          command = addenv(`$(Base.julia_cmd()) --project=$(Base.active_project()) --startup-file=no -e "using JiL; include(raw\"$path\")"`,
                           "JULIA_LOAD_PATH" => join([joinpath(dir, "packages"), "@", "@stdlib"], separator),
                           "JULIA_DEPOT_PATH" => join([joinpath(dir, "depot"); DEPOT_PATH], separator))
        write(path, script)
        @test readchomp(command) == "(11 4 2)(AppPoint (app lib) (app lib) new)"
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
          include_string(Main, text)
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
    let mod = Core.eval(Main, :(module EvalsJiL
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
  let mod = Core.eval(Main, :(module AssignsJulia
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

@testset "Stack use" begin
  @testset "Long lists" begin
    let n = 200_000,
        elts = [1:n;],
        l = list(elts...),
        same = list(elts...),
        as_vector(l) = collect(Any, l)
      @test last(l) == l[n] == n
      @test l == same && isequal(l, same) && hash(l) == hash(same)
      @test l != list(elts..., 0) && l != list(elts[1:end-1]..., 0)
      @test as_vector(map(x -> x + 1, l)) == elts .+ 1
      @test as_vector(filter(isodd, l)) == filter(isodd, elts)
      # When the new element changes the type of the list, all others are converted
      @test as_vector(cons(:a, l)) == [:a; elts]
      let jil(text) = Base.invokelatest(eval_jil("(lambda (l same n) $text)"), l, same, n)
        @test as_vector(jil("(append l '(a) same)")) == [elts; :a; elts]
        @test as_vector(jil("`(a ,@l b)")) == [:a; elts; :b]
        @test as_vector(jil("(apply list* (list 0 l))")) == [0; elts]
        @test jil("(and (eq? l same) (eqv? l same) (equal? l same) (proper-list? l))")
        @test jil("(or (eq? l (cdr l)) (eqv? l (cons 'a l)) (equal? (cons 1.0 l) (cons 1 l)))") == false
        @test jil("(map (lambda (find) (find n l)) (list memq memv member))") == list(list(n), list(n), list(n))
        @test jil("(let ((al (map (lambda (x) (list x x)) l)))
                     (map (lambda (find) (find n al)) (list assq assv assoc)))") == list(list(n, n), list(n, n), list(n, n))
      end
    end
  end
  @testset "List operations" begin
    # The type of the elements must be the same as when consing one by one
    let consed(elts, tail=nil) = foldr(cons, elts; init=tail),
        same_list(l1, l2) = typeof(l1) === typeof(l2) && l1 == l2
      for elts in ([], [1, 2], [1, 2.0], [:a, 1, "b"], [1, nothing], [list(1), nil, list(:a)], Any[1, 2], [Int, 1])
        @test same_list(list(e for e in elts), consed(elts))
        for tail in (nil, list(1), list(:b, 2), list("a", "b"))
          @test same_list(eval_jil("append")(consed(elts), tail), consed(elts, tail))
        end
      end
    end
    @test eval_jil("(list (append) (append '() '()) (append '(1)) (append '(1) 2) (append '() 2) (append '(1) '(2) '() '(3)))") ==
          list(nil, nil, list(1), cons(1, 2), 2, list(1, 2, 3))
    @test eval_jil("(list (list* 1) (list* 1 2) (list* 1 2 '(3)))") == list(1, cons(1, 2), list(1, 2, 3))
    @test eval_jil("(map proper-list? (list '() '(1 2) '(1 . 2) '(1 2 . 3) 1))") == list(true, true, false, false, false)
    @test eval_jil("(list (assoc 2.0 '((1 a) (2 b)) =) (member 2.0 '(1 2 3) =) (memq 'd '(a b)))") == list(list(2, :b), list(2, 3), false)
    # Elements are only the same when they have the same type
    @test eval_jil("(map (lambda (l) (eq? '(1 (2 b)) l)) '((1 (2 b)) (1 (2 c)) (1 (2.0 b)) (1) (1 (2 b) 3)))") ==
          list(true, false, false, false, false)
    @test_throws BoundsError list(1, 2)[3]
    @test_throws BoundsError list(1, 2)[0]
    # A macro argument might be the tail of another list
    @test eval_jil("(begin (macro st-m (form) (let ((l (cons 'list (cdr (cons 0 form))))) (append l (list (length l) (last l)))))
                           (st-m (1 2 3)))") == list(1, 2, 3, 4, 3)
  end
  @testset "Generators with a source that changes" begin
    let work = [1, 2]
      @test list((x < 5 && push!(work, x + 2); x) for x in work) == list(1, 2, 3, 4, 5, 6)
    end
    let work = ["a", "b", "c", "d"]
      @test list(pop!(work) for _ in work) == list("d", "c")
    end
  end
  @testset "Lists as keys" begin
    # Equal lists have the same hash, even when the types of the lists are different
    @test isequal(list(1, 2), tail(list(:a, 1, 2))) && hash(list(1, 2)) == hash(tail(list(:a, 1, 2)))
    @test length(unique([list(big(1)), list(big(1)), cons(big(1), 2), cons(big(1), 2), list(1, list()), list(1, list())])) == 3
    @test isequal(list(NaN, missing), list(NaN, missing)) && !isequal(list(0.0), list(-0.0)) && !isequal(list(1), list(1, 2))
    @test Dict(list(1, 2) => :found)[tail(list(:a, 1, 2))] == :found
  end
  @testset "Loops" begin
    let n = 1_000_000
      @testset "$text" for text in [
          "(do ((i 0 (+ i 1))) ((= i $n) i))",
          "(let loop ((i 0)) (if (= i $n) i (loop (+ i 1))))",
          # All the places that are in tail position
          "(let loop ((i 0)) (cond ((= i $n) i) ((odd? i) (loop (+ i 1))) (else 0 (loop (+ i 1)))))",
          "(let loop ((i 0)) (case (= i $n) ((#t) i) (else (loop (+ i 1)))))",
          "(let loop ((i 0)) (when (<= i $n) (if (= i $n) i (loop (+ i 1)))))",
          "(let loop ((i 0)) (unless (> i $n) (if (= i $n) i (loop (+ i 1)))))",
          "(let loop ((i 0)) (let* ((j i) (k (+ j 1))) (let-values (((a b) (values j k))) (if (= a $n) a (loop b)))))",
          "(let ((r 0)) (let loop ((i 0)) (set! r i) (and (< i $n) (loop (+ i 1)))) r)",
          "(let ((r 0)) (let loop ((i 0)) (set! r i) (or (= i $n) (loop (+ i 1)))) r)",
          "(let loop ((i 0)) (define j (+ i 1)) (if (= i $n) i (macrolet ((next (x) `(loop ,x))) (next j))))",
          # An inner loop that continues the outer one, even with the same name
          "(let outer ((i 0)) (if (= i $n) i (let inner ((j 0)) (if (< j 2) (inner (+ j 1)) (outer (+ i 1))))))",
          "(let loop ((i 0)) (if (= i $n) i (begin (let loop ((j 0)) (if (< j 2) (loop (+ j 1)) j)) (loop (+ i 1)))))",
          "(let loop ((i 0)) (if (= i $n) i (begin (let loop ((j 0)) (if (< j 2) (+ 1 (loop (+ j 1))) j)) (loop (+ i 1)))))",
          # The other uses of the name do not matter
          "(let loop ((i 0)) (if (< i 0) 1 (if (= i $n) (+ i (loop -1) -1) (loop (+ i 1)))))"]
        @test eval_jil(text) == n
      end
    end
  end
  @testset "Definitions in the inits of a loop" begin
    # They are outside of the scope of the loop
    @test eval_jil("(let loop ((i (begin (def st-i1 5) st-i1))) (if (< i 8) (loop (+ i 1)) ((lambda () i)))) st-i1") == 5
    @test eval_jil("(let loop ((i (begin (def (st-i2) 5) (st-i2)))) (if (< i 8) (loop (+ i 1)) i)) (st-i2)") == 5
    @test eval_jil("(let () (do ((i (begin (def k 5) k) (+ i 1))) ((= i 8) k)))") == 5
  end
  @testset "Meaning of the loops" begin
    @testset "$text" for (text, value) in [
        # Each iteration has its own variables
        "(do ((i 0 (+ i 1)) (acc '() (cons (lambda () i) acc))) ((= i 3) (map (lambda (f) (f)) acc)))" => list(2, 1, 0),
        "(let loop ((i 0) (acc '())) (if (= i 3) (map (lambda (f) (f)) acc) (loop (+ i 1) (cons (lambda () (set! i (+ i 10)) i) acc))))" => list(12, 11, 10),
        # which are updated together and can be assigned
        "(let loop ((a 1) (b 2) (n 3)) (if (= n 0) (list a b) (loop b a (- n 1))))" => list(2, 1),
        "(do ((i 0 (+ i 1)) (s 0 (+ s i))) ((> i 5) (list i s)) (set! i (+ i 1)))" => list(6, 9),
        "(let ((x 0)) (let loop ((i 0)) (if (< i 3) (loop (set! x (+ i 1))) (list i x))))" => list(3, 3),
        # The number of variables is arbitrary
        "(let ((k 0)) (do () ((= k 3) k) (set! k (+ k 1))))" => 3,
        "(let ((k 0)) (let loop () (if (= k 3) k (begin (set! k (+ k 1)) (loop)))))" => 3,
        "(let loop (((a b) (values 1 2)) (n 3)) (if (= n 0) (list a b) (loop (values b (+ a b)) (- n 1))))" => list(5, 8),
        "(do ((i 0 (+ i 1))) ((= i 3)))" => nothing,
        # The body of a do might use another loop
        "(let loop ((n 0) (s 0)) (if (= n 3) s (do ((i 0 (+ i 1))) ((= i 2) (loop (+ n 1) (+ s 1))))))" => 3,
        # The name is a function, which can be used in all other ways
        "(let loop ((l '(1 (2 (3 4)) 5))) (cond ((null? l) 0) ((list? l) (+ (loop (car l)) (loop (cdr l)))) (else l)))" => 15,
        "(let loop ((t '(1 (2 3)))) (if (list? t) (apply + (map loop t)) t))" => 6,
        "(let loop ((i 0)) (if (< i 3) ((lambda () (loop (+ i 1)))) i))" => 3,
        "(let loop ((i 0)) (if (< i 3) (try (loop (+ i 1)) e 'error) i))" => 3,
        "(let loop ((i 0) (j 0)) (if (< i 3) (loop (... (list (+ i 1) i))) (list i j)))" => list(3, 2),
        "(procedure? (let loop ((i 0)) loop))" => true,
        # unless there is another variable with that name
        "(let loop ((i 0)) (if (< i 3) (let ((loop (lambda (x) (list 'other x)))) (loop i)) i))" => list(:other, 0),
        "(let loop ((i 0)) (let () (define (loop x) (list 'other x)) (loop i)))" => list(:other, 0),
        "(let loop ((i 0)) (define (loop x) (list 'other x)) (loop i))" => list(:other, 0),
        "(let loop ((i 0)) (set! loop (lambda (x) (list 'other x))) (loop i))" => list(:other, 0),
        "(let f ((f (lambda (x) (+ x 41)))) (f 1))" => 42,
        "(let f ((f +) (n 1)) (if (procedure? f) (f n 5) (list 'wrong f n)))" => 6,
        "(let f (((f n) (values (lambda (x) (list 'other x)) 1))) (f n))" => list(:other, 1),
        "(let loop ((i 0)) (let f ((f (lambda (x) (* x 2)))) (if (< i 3) (loop (+ i 1)) (f i))))" => 6,
        "(let loop ((i 4)) (if (> i 100) 'wrong (julia \"let (; loop) = (; loop = x -> 2x); loop(i); end\")))" => 8,
        # A return in Julia code is still from the function of the loop
        "(list (let loop ((i 0)) (if (< i 3) (loop (+ i 1)) (begin (julia \"return i\") 0))) 1)" => list(3, 1),
        "(list (let loop ((i 0)) (for (x '(1 2 3)) (if (> x 1) (julia \"return x\") x)) 0) 1)" => list(2, 1),
        "(list (let loop ((i 0)) (julia \"for k in 1:3; k == 2 && break; end\") (if (< i 3) (loop (+ i 1)) i)) 1)" => list(3, 1)]
      @test isequal(eval_jil(text), value)
      @test isequal(eval_jil("(define (st-f) $text) (st-f)"), value)
    end
    @test error_of(() -> eval_jil("(define (st-g) (let loop ((i 0)) (if (< i 3) (loop) i))) (st-g)")) isa MethodError
    @test eval_jil("(@testset \"named let\" (let loop ((i 0)) (@test (< i 5)) (if (< i 3) (loop (+ i 1)) i)))") isa Test.DefaultTestSet
    # Julia duplicates the code in a finally
    @test eval_jil("(julia \"macro st_finally(e) esc(:(try; 1 == 1 && 2; finally; \$e; end)) end\")
                    (define (st-h) (@st_finally (let loop ((i 0)) (if (< i 3) (loop (+ i 1)) i)))) (st-h)") == 2
  end
  @testset "Efficiency" begin
    let f = eval_jil("(define (st-sum n) (let loop ((i 0) (s 0)) (if (= i n) s (loop (+ i 1) (+ s i))))) st-sum"),
        g = eval_jil("(define (st-do n) (do ((i 0 (+ i 1)) (s 0 (+ s i))) ((= i n) s))) st-do")
      for f in (f, g)
        @test Base.return_types(f, (Int,)) == [Int]
        @test Base.invokelatest(f, 5) == 10
        @test Base.invokelatest(f -> (f(5); @allocated f(1000)), f) == 0
      end
    end
    # Julia does not compile all toplevel forms, but the loops are, because they are in functions
    @testset "$text" for text in [
        "(def st-x LOOP)",
        "(begin (define (st-y x) x) LOOP)",
        "(let ((f (lambda (x) x))) (f LOOP))",
        "(let loop ((i 0) (s LOOP)) (if (= i 3) s (loop (+ i 1) s)))"]
      let loop(n) = "(let loop ((i 0) (s 0)) (if (= i $n) s (loop (+ i 1) (+ s i))))",
          allocated(n) = @allocated eval_jil(replace(text, "LOOP" => loop(n)))
        allocated(1)
        # The interpreter allocates in each iteration
        @test allocated(1_000_000) < allocated(1) + 1_000_000
      end
    end
  end
end
#=
(define range
(case-lambda
((e) (range 0 e))
((b e) (do ((r '() (cons e r))
(e (- e 1) (- e 1)))
((< e b) r)))))
(range 3)" == (0 1 2)
(range 3 5)" == (3 4)

(define add3
(lambda (x) (+ x 3)))
(add3 3)" == 6
(define first car)
(first '(1 2))" == 1
=#

#=
(define-record-type <pare>
(kons x y)
pare?
(x kar set-kar!)
(y kdr))

    @test jilEval"(pare? (kons 1 2))" == true
    @test jilEval"(pare? (cons 1 2))" == false
    @test jilEval"(kar (kons 1 2))" == 1
    @test jilEval"(kdr (kons 1 2))" == 2
    @test jilEval"(let ((k (kons 1 2)))
(set-kar! k 3)
(kar k))" == 3
=#

#=
x" == (a . 4)
(eqv? x y)" == true
y" == (a . 4)
(list? y)" == false
(set-cdr! x x)" == unspecified
(list? x)" == false
=#
#=
(list-set! '(0 1 2) 1 "oops")" == error ; constant list
=#
#=
(define a '(1 8 2 8)) ; a may be immutable
(define b (list-copy a))
(set-car! b 3) ; b is mutable
b" == (3 8 2 8)
a" == (1 8 2 8)
=#
#=
    @test jilEval"(define (f) (make-string 3 #\*))
    @test jilEval"(define (g) "***")
    @test jilEval"(string-set! (f) 0 #\?)" == unspecified
    @test jilEval"(string-set! (g) 0 #\?)" == error
    @test jilEval"(string-set! (symbol->string 'immutable)
0
#\?)" == error

(define a "12345")
(define b (string-copy "abcde"))
(string-copy! b 1 a 0 2)
b" == "a12de"
=#
#=
(define a #(1 8 2 8)) ; a may be immutable
(define b (vector-copy a))
(vector-set! b 0 3) ; b is mutable
b" == #(3 8 2 8)
(define c (vector-copy b 1 3))
c" == #(8 2)
=#

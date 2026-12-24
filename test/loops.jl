include("helpers.jl")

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

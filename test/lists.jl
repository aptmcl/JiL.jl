include("helpers.jl")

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

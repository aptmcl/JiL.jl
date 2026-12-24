include("helpers.jl")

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
    @test JiL.class_cpl(Here.CplBoth) ==
          [Here.CplBoth, Here.CplMixin, Here.CplDerived, Here.CplBase, JiL.Object, JiL.Top]
    # The order of the superclasses is preserved in the subclasses.
    eval_jil("(defclass CplPrintable () ())
              (defclass CplWidget (CplMixin CplPrintable) ()) (defclass CplOther (CplMixin) ())
              (defclass CplButton (CplWidget CplOther) ())")
    @test JiL.class_cpl(Here.CplButton) ==
          [Here.CplButton, Here.CplWidget, Here.CplOther, Here.CplMixin, Here.CplPrintable, JiL.Object, JiL.Top]
    # Object and Top come last no matter what.
    for supers in [[], [JiL.Top], [JiL.Object, Here.CplBase]]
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
    let a = JiL.new(Here.SpecA),
        generic = JiL.new_generic(:spec_g)
      JiL.add_method!(generic, JiL.new_method([Here.SpecA], (next, x, rest...) -> (:rest, length(rest))))
      @test generic(a, 1, 2) == (:rest, 2)
      JiL.add_method!(generic, JiL.new_method([Here.SpecA, Here.SpecA], (next, x, y) -> :two))
      @test generic(a, a) == :two
      @test generic(a, 1) == (:rest, 1)
      # Both have the same effective specializers, so the second replaces the first.
      JiL.add_method!(generic, JiL.new_method([Here.SpecA, JiL.Top], (next, x, y) -> :old))
      JiL.add_method!(generic, JiL.new_method([Here.SpecA], (next, x, y) -> :new))
      @test generic(a, 1) == :new
      # The parameter for the next method might have a type.
      JiL.add_method!(generic, JiL.new_method([Here.SpecB], (next::Function, x) -> :typed))
      @test generic(JiL.new(Here.SpecB)) == :typed
      # The specializers might be in any collection, e.g., a list.
      let generic = JiL.new_generic(:spec_h)
        JiL.add_method!(generic, JiL.new_method(list(Here.SpecA), (next, x, rest...) -> :rest))
        JiL.add_method!(generic, JiL.new_method((Here.SpecA,), (next, x) -> :one))
        @test generic(a) == :one
      end
      JiL.add_method!(JiL.print_object, JiL.new_method([Here.SpecB], (next, obj, io) -> print(io, "<my B>")))
      @test string(JiL.new(Here.SpecB)) == "<my B>"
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
      @test isequal(slots(Here.RedA), [:a => 1, :b => 2, :c => missing])
      # b has no initform there, so it is inherited
      @test isequal(slots(Here.RedB), [:a => 10, :b => 2, :c => 30])
      @test isequal(slots(Here.RedC), [:d => missing, :b => 20, :a => 10, :c => 30])
      # An explicit missing is not the same as no initform
      @test isequal(slots(Here.RedD), [:a => missing, :b => 2, :c => missing])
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
    @test string.(Here.var"role-log") == ["before-b", "before-a", "b", "a", "after-a", "after-b"]
    @test eval_jil("(begin (empty! role-log) (role-f (new RoleA)))") === Symbol("result-a")
    @test string.(Here.var"role-log") == ["before-a", "a", "after-a"]
    @test sort(JiL.method_role.(JiL.generic_methods(Here.var"role-f"))) == [:after, :after, :before, :before, :primary, :primary]
    # Defining a method again only replaces the one with the same role
    eval_jil("(defmethod role-f :before ((x RoleA)) (role-note 'new))")
    @test eval_jil("(begin (empty! role-log) (role-f (new RoleA)) (string (first role-log)))") == "new"
    @test_throws "No applicable primary method for function role-g" eval_jil(
      "(defmethod role-g :before ((x RoleA)) 1) (role-g (new RoleA))")
    @test_throws "No next method" eval_jil(
      "(defmethod role-h :before ((x RoleA)) (call_next_method)) (defmethod role-h ((x RoleA)) 1) (role-h (new RoleA))")
    @test occursin("Unknown role around",
                   sprint(showerror, error_of(() -> include_string(Here, "@defmethod around role_i(x) = 1"))))
    for role in (":around", ":After", "before", "around")
      @test occursin("Unknown role $role in the definition of a method of role-i",
                     sprint(showerror, error_of(() -> eval_jil("(defmethod role-i $role ((x RoleA)) 1)"))))
    end
    @test_throws "Unknown method role" JiL.new_method([], (next, x) -> x, :around)
    # The same, in Julia
    include_string(Here, "@defmethod role_j(x::RoleA) = push!(var\"role-log\", 1)
                          @defmethod after role_j(x::RoleA) = push!(var\"role-log\", 2)
                          empty!(var\"role-log\"); role_j(new(RoleB))")
    @test Here.var"role-log" == [1, 2]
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
      @test include_string(Here, "param_h = nothing; $(join(order, "; ")); (param_h(1), param_h(1, 2), param_h(1, 2, 3))") == (:one, :two, :rest)
    end
    for (params, message) in ["x::ParamA; k=1" => "cannot have keyword parameters",
                              "x::ParamA, y::ParamA=1" => "Unsupported parameter y::ParamA=1",
                              "x::ParamA, y::ParamA..." => "Unsupported parameter",
                              "(x, y)" => "Unsupported parameter (x, y)"]
      @test occursin(message, sprint(showerror, error_of(() -> include_string(Here, "@defmethod param_i($params) = 1"))))
    end
    # The other methods do not change the order
    @test include_string(Here, "@defmethod param_k(x::ParamA) = :one; @defmethod before param_k(x::ParamA) = 0
                                @defmethod param_k(x::ParamA, y=1) = :two; param_k(new(ParamA))") == :one
    # Names that have a special meaning in lists of parameters
    @test eval_jil("(defmethod param-l ((kw ParamA) (parameters ParamA) (kw kw2 3)) kw2) (param-l (new ParamA) (new ParamA))") == 3
    # A rest parameter might have the name of a role
    @test eval_jil("(defmethod param-m before before) (param-m 1 2)") == list(1, 2)
    # Several forms in the body, including definitions
    @test eval_jil("(defmethod param-j ((x ParamA)) (define y 1) (set! y (+ y 1)) (list y)) (param-j (new ParamA))") == list(2)
  end
  @testset "Invalid definitions" begin
    @test_throws "cannot be specialized on Int64" include_string(Here, "@defmethod invalid_f(x::Int) = 1")
    @test_throws "cannot be specialized on 1" JiL.new_method([1], (next, x) -> 1)
    # In another module, because Julia functions are constants
    let mod = Core.eval(Here, :(module InvalidDefinitions using JiL; julia_f(x) = x; end))
      @test_throws "julia_f is already a function" include_string(mod, "@defmethod julia_f(x) = 1")
      @test_throws "not a generic function" include_string(mod, "@defclass(C, [], []); @defmethod C(x) = 1")
    end
    @test_throws "not a generic function" JiL.add_method!(sin, JiL.new_method([], (next, x) -> 1))
    for signature in ("invalid_g(x)::Int", "invalid_g(x) where T")
      @test occursin("Unsupported definition of a method: invalid_g(x)",
                     sprint(showerror, error_of(() -> include_string(Here, "@defmethod $signature = 1"))))
    end
    @test occursin("Invalid class name", sprint(showerror, error_of(() -> include_string(Here, "@defclass($Here.C, [], [])"))))
    for (combination, text) in ["and" => "@defgeneric invalid_g(x) and", "or" => "@defgeneric invalid_g(x) or"]
      @test occursin("combination $combination is not supported", sprint(showerror, error_of(() -> include_string(Here, text))))
    end
    @test occursin("combination and is not supported", sprint(showerror, error_of(() -> eval_jil("(defgeneric invalid-g (x) and)"))))
    @test occursin("Unknown option", sprint(showerror, error_of(() -> include_string(Here, "@defclass(InvalidC, [], [[a, other=1]])"))))
  end
  @testset "Errors about any instance" begin
    let class = JiL.new_class(:Described, [], [:a]),
        generic = JiL.new_generic(:described_f)
      JiL.add_method!(generic, JiL.new_method([Here.ParamA], (next, x) -> 1))
      @test_throws "function described_f with arguments (<Described>)" generic(JiL.new(class))
      @test_throws "function described_f with arguments (1, <Class Described>, <GenericFunction described_f>)" generic(1, class, generic)
      @test_throws "No slot b in instances of <Class Described>" JiL.new(class).b
      # Even when the instance cannot be printed
      JiL.add_method!(JiL.print_object, JiL.new_method([class], (next, x, io) -> error("unprintable")))
      @test_throws "with arguments (<Described>)" generic(JiL.new(class))
    end
  end
  @testset "Classes that add behaviour to others" begin
    eval_jil("(defclass Shape () ()) (defclass Device () ())
              (defclass Line (Shape) (from to)) (defclass Circle (Shape) (center radius))
              (defclass Screen (Device) ()) (defclass Printer (Device) ())
              (defgeneric draw (shape device))
              (defmethod draw ((shape Line) (device Screen)) (println \"line on screen\"))
              (defmethod draw ((shape Circle) (device Screen)) (println \"circle on screen\"))
              (defmethod draw ((shape Line) (device Printer)) (println \"line on printer\"))
              (defmethod draw ((shape Circle) (device Printer)) (println \"circle on printer\"))
              (defclass ColorMixin () ((color :reader get-color :writer set-color!)))
              (defmethod draw ((s ColorMixin) (d Device))
                (let ((previous (get-device-color d)))
                  (set-device-color! d (get-color s))
                  (call_next_method)
                  (set-device-color! d previous)))
              (defclass ColoredLine (ColorMixin Line) ()) (defclass ColoredCircle (ColorMixin Circle) ())
              (defclass ColoredPrinter (Printer) ((ink :initform 'black :reader get-device-color :writer set-ink!)))
              (defmethod set-device-color! ((d ColoredPrinter) color)
                (println \"ink \" color)
                (set-ink! d color))")
    @test eval_jil("(class-direct-superclasses ColoredCircle)") == [Here.ColorMixin, Here.Circle]
    @test output_of(() -> eval_jil("(for (device (list (new Screen) (new Printer)))
                                      (for (shape (list (new Line) (new Circle)))
                                        (draw shape device)))")) ==
          "line on screen\ncircle on screen\nline on printer\ncircle on printer\n"
    @test output_of(() -> eval_jil("(let ((printer (new ColoredPrinter)))
                                      (for (shape (list (new Line) (new ColoredCircle (kw color 'red)) (new ColoredLine (kw color 'blue))))
                                        (draw shape printer)))")) ==
          "line on printer\nink red\ncircle on printer\nink black\nink blue\nline on printer\nink black\n"
  end
  @testset "Copies" begin
    eval_jil("(defclass Copied () (a self))")
    let original = JiL.new(Here.Copied, a=[1, 2], self=Here.Copied)
      original.self = original
      let copy = deepcopy(original)
        @test copy !== original && copy.self === copy
        @test JiL.class_of(copy) === Here.Copied
        @test copy.a == [1, 2] && copy.a !== original.a
      end
      # Classes and functions are the same
      @test deepcopy([Here.Copied, JiL.print_object, original])[1:2] == [Here.Copied, JiL.print_object]
    end
  end
  @testset "Macros only depend on the names of the user" begin
    let mod = Core.eval(Here, :(module OnlyImports import JiL; end))
      @test include_string(mod, "JiL.@defclass(C, [], [a=1, [b, initform=2, reader=get_b, writer=set_b]])
                                 JiL.@defgeneric f(x)
                                 JiL.@defmethod f(x::C) = (x.a, get_b(x))
                                 JiL.@defmethod JiL.print_object(x::C, io) = print(io, \"only imports\")
                                 set_b(JiL.new(C), 3)
                                 (f(JiL.new(C)), string(JiL.new(C)))") == ((1, 2), "only imports")
    end
    # In the macros of the user
    let mod = Core.eval(Here, :(module UserMacros using JiL; end))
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
    let mod = Core.eval(Here, :(module OtherNames using JiL; end))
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
    let (a, b, f) = (Here.RepA, Here.RepB, Here.var"rep-f")
      # The same superclasses and slots
      @test_logs eval_jil("(defclass RepA () ((x :initform 2))) (defclass RepB (RepA) ()) (defgeneric rep-f (x))")
      @test (Here.RepA, Here.RepB, Here.var"rep-f") == (a, b, f)
      @test eval_jil("(list (rep-f rep-old) (rep-f (new RepB)) (. (new RepB) x) (. rep-old x))") == list(:a, :a, 2, 1)
      eval_jil("(defmethod rep-f ((x RepA)) 'new)")
      @test length(JiL.generic_methods(f)) == 1
      # Other slots
      @test_logs (:warn, r"class RepA was redefined") eval_jil("(defclass RepA () (x y))")
      @test Here.RepA !== a
      @test eval_jil("(rep-f rep-old)") == :new
      @test_throws "No applicable method" eval_jil("(rep-f (new RepA))")
    end
    # The generic function of another module is not reused by an explicit definition
    let mod = Core.eval(Here, :(module RepeatedGeneric using JiL; end))
      @test include_string(mod, "@defgeneric print_object(x); (print_object === JiL.print_object, length(print_object.methods))") == (false, 0)
    end
    @test eval_jil("(let ((rep-g 1)) (let () (defgeneric rep-g (x)) (defmethod rep-g (x) x) (defgeneric rep-g (x)) (rep-g 3)))") == 3
  end
  @testset "Definitions in local scopes" begin
    let mod = Core.eval(Here, :(module LocalMethods using JiL; end))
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
    let object = JiL.new(Here.Copied)
      @test propertynames(object) == (:a, :self)
      @test hasproperty(object, :a) && !hasproperty(object, :func)
    end
    let method = JiL.new_method([Here.Copied], (next, x) -> 1)
      @test string(method) == "<MultiMethod (Copied)>"
      JiL.add_method!(JiL.new_generic(:shown_f), method)
      @test string(method) == "<MultiMethod shown_f(Copied)>"
    end
  end
  @testset "Metaobject protocol" begin
    include_string(Here, """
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
    let b = JiL.new(Here.ProtoB)
      @test [Here.proto_f(b) for _ in 1:3] == fill((:b, :a), 3)
      @test Here.proto_f.calls == 3
      @test [Here.proto_g(b, r) for r in (false, true, false)] == [:b, :a, :b]
    end
    @test [JiL.new(Here.ProtoCounted).a for _ in 1:3] == [1, 1, 1]
    @test Here.ProtoCounted.count == 3
    # The parts of the protocol might be combined in another way
    include_string(Here, """
      @defclass(ComposedFunction, [GenericFunction], [], metaclass=Callable)
      @defmethod compute_apply_generic(generic::ComposedFunction) =
        (args...) -> compute_apply_methods(generic)(compute_methods(generic)(args), args)
      proto_i = new(ComposedFunction, name=:proto_i)
      @defmethod proto_i(x::ProtoA) = :a""")
    @test Here.proto_i(JiL.new(Here.ProtoB)) == :a
    @test_throws "No applicable method for function proto_i with arguments (1)" Here.proto_i(1)
    # Any collection is accepted in the creation of a class
    @test eval_jil("(let ((class (new-class 'FromLists (list ProtoA) (list 'x 'y)))) (. (new class (kw y 3)) y))") == 3
    # Functions that were already called see the changes in the protocol
    include_string(Here, "
      @defclass(LateFunction, [GenericFunction], [], metaclass=Callable)
      late_f = new(LateFunction, name=:late_f); @defmethod late_f(x) = x")
    @test [Here.late_f(i) for i in 1:2] == [1, 2]
    include_string(Here, "@defmethod compute_apply_methods(generic::LateFunction) = (methods, args) -> :late")
    @test Here.late_f(1) == :late
    # An extension is always called, even when it had the default result
    include_string(Here, """
      const proto_tracing = Ref(false)
      @defclass(TracedFunction, [GenericFunction], [calls=0], metaclass=Callable)
      @defmethod compute_methods(generic::TracedFunction) = (generic.calls += 1; call_next_method())
      @defmethod compute_apply_methods(generic::TracedFunction) =
        proto_tracing[] ? (methods, args) -> :traced : call_next_method()
      @defmethod JiL.no_applicable_method(generic::TracedFunction, args) = :default
      proto_h = new(TracedFunction, name=:proto_h)
      @defmethod proto_h(x::ProtoA) = :a""")
    let a = JiL.new(Here.ProtoA)
      @test [Here.proto_h(a), Here.proto_h(a), Here.proto_h(1)] == [:a, :a, :default]
      @test Here.proto_h.calls == 3
      Here.proto_tracing[] = true
      @test Here.proto_h(a) == :traced
    end
  end
  @testset "Remembered methods" begin
    let generic = JiL.new_generic(:memory_f),
        add(specializers, procedure) = JiL.add_method!(generic, JiL.new_method(specializers, procedure)),
        (a, b) = (JiL.new(Here.ProtoA), JiL.new(Here.ProtoB))
      add([], (next, x) -> :top)
      @test (generic(a), generic(b), generic(1)) == (:top, :top, :top)
      add([Here.ProtoA], (next, x) -> (:a, next()))
      @test (generic(a), generic(b), generic(1)) == ((:a, :top), (:a, :top), :top)
      add([Here.ProtoB], (next, x) -> (:b, next()))
      @test (generic(a), generic(b), generic(1)) == ((:a, :top), (:b, (:a, :top)), :top)
      # When the Julia types also matter
      add([Here.ProtoB], (next, x, y::Int) -> :int)
      @test generic(b, 1) == :int
      @test_throws "No applicable method" generic(b, "a")
      @test generic(b, 1) == :int
    end
    # A Julia function might have new methods
    let generic = JiL.new_generic(:memory_g)
      include_string(Here, "memory_g_method(next, x) = 1")
      JiL.add_method!(generic, JiL.new_method([], (next, x...) -> 0))
      JiL.add_method!(generic, JiL.new_method([JiL.Top], Here.memory_g_method))
      @test (generic(1), generic(1, 2)) == (1, 0)
      include_string(Here, "memory_g_method(next, x, y) = 2")
      @test Base.invokelatest(generic, 1, 2) == 2
    end
    # A generated function, where Julia does not allow reflection
    include_string(Here, """
      const memory_b = new(ProtoB)
      @defmethod memory_e(x::ProtoA) = 1
      @defmethod memory_e(x::ProtoB) = 1 + call_next_method()
      @generated memory_generated(x) = memory_e(memory_b)""")
    @test Here.memory_generated(1) == 2
    # It uses the methods that existed when it was defined, as in Julia
    include_string(Here, "@defclass(MemoryG, [ProtoB], []); const memory_g_b = new(MemoryG)")
    include_string(Here, "@generated memory_generated2(x) = memory_e(memory_g_b)")
    include_string(Here, "@defmethod memory_e(x::MemoryG) = 3")
    @test Here.memory_e(Here.memory_g_b) == 3
    @test Here.memory_generated2(1) == 2
    # Many combinations of classes: copying the table for each one would take tens of times longer
    let generic = JiL.new_generic(:memory_c),
        instances = [JiL.new(JiL.new_class(Symbol(:Combined, i), [Here.ProtoA], [])) for i in 1:150]
      JiL.add_method!(generic, JiL.new_method([Here.ProtoA, Here.ProtoA], (next, x, y) -> 1))
      generic(instances[1], instances[1])
      let (total, seconds) = @timed sum(generic(x, y) for x in instances, y in instances)
        @test total == 150^2
        @test seconds < 5
      end
    end
    # The methods might be removed
    let generic = JiL.new_generic(:memory_r), b = JiL.new(Here.ProtoB)
      JiL.add_method!(generic, JiL.new_method([Here.ProtoA], (next, x) -> :a))
      for remove in [() -> generic.methods = filter(m -> JiL.method_specializers(m) != [Here.ProtoB], generic.methods),
                     () -> popfirst!(generic.methods)]
        JiL.add_method!(generic, JiL.new_method([Here.ProtoB], (next, x) -> :b))
        @test generic(b) == :b
        remove()
        @test generic(b) == :a
      end
    end
    # Code that started before the definition of a method
    include_string(Here, "@defmethod memory_w(x::ProtoA) = :a")
    let b = JiL.new(Here.ProtoB), start = Channel(0), results = Channel(1),
        task = @async(for _ in start put!(results, Here.memory_w(b)) end)
      put!(start, 1)
      @test take!(results) == :a
      include_string(Here, "@defmethod memory_w(x::ProtoB) = :b")
      put!(start, 1)
      @test take!(results) == :b
      @test Here.memory_w(b) == :b
      include_string(Here, "@defmethod memory_w(x::ProtoB) = :new")
      @test Here.memory_w(b) == :new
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
    let generic = JiL.new_generic(:memory_i), b = JiL.new(Here.ProtoB)
      JiL.add_method!(generic, JiL.new_method([Here.ProtoA], (next, x) -> 1))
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

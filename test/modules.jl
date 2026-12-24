include("helpers.jl")

@testset "Modules" begin
  @testset "JiL macros in modules" begin
    Core.eval(Here, :(module MacroUser
                        using JiL
                        include_string(MacroUser, """#lang:jil
                          (define (sign x) (cond ((< x 0) -1) ((> x 0) 1) (else 0)))
                          (def signs (map sign '(-5 0 5)))""")
                      end))
    @test Here.MacroUser.signs == list(-1, 0, 1)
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
          include_string(Here, "(module JiLBroken\n  (def a 1)\n  (def b\n    (car 1)))", "broken.jil")
        catch
          stacktrace(catch_backtrace())
        end
      @test any(frame -> endswith(String(frame.file), "broken.jil") && frame.line in 3:4, trace)
    end
  end
  @testset "Using modules" begin
    # In JiL and in Julia, entirely, selectively, and with other names
    let use(using_form, name="jm-inc") =
          let mod = Core.eval(Here, :(module $(gensym(:Use)) using JiL end))
            include_string(mod, "$using_form\n($name 5)\n")
          end
      @test use("(using $Here.JiLModule)") == 6
      @test use("using $Here.JiLModule") == 6
      @test use("using $Here.JiLModule: var\"jm-inc\"") == 6
      @test use("import $Here.JiLModule: var\"jm-inc\"") == 6
      @test use("import $Here.JiLModule: var\"jm-inc\" as inc", "inc") == 6
      @test error_of(() -> use("import $Here.JiLModule")) isa UndefVarError
    end
    @test eval_jil("(using Dates LinearAlgebra) (string (Day 1))") == "1 day"
    @test error_of(() -> eval_jil("(using NoSuchPackageForJiL)")) isa ArgumentError
  end
  @testset "JiL macros and other definitions" begin
    # LinearAlgebra exports a function cond
    Core.eval(Here, :(module UsesCond
                        using JiL, LinearAlgebra
                        condition = cond([1 0; 0 1])
                        include_string(UsesCond, "(def x (cond (false 1) (else 2)))")
                      end))
    @test (Here.UsesCond.condition, Here.UsesCond.x) == (1.0, 2)
    # But explicit imports and definitions are respected
    Core.eval(Here, :(module ImportsCond
                        using JiL
                        using LinearAlgebra: cond
                        when(x) = 10x
                        include_string(ImportsCond, "(def x (+ (cond (julia \"[1.0 0.0; 0.0 1.0]\")) (when 1)))")
                      end))
    @test Here.ImportsCond.x == 11.0
    # and do not affect the other macros of JiL
    @test include_string(Here.ImportsCond, "(case 2 ((1) 'a) (else 'b))") == :b
    @test include_string(Here.ImportsCond, "(guard (e (true 'handled)) (error \"a\"))") == :handled
    Core.eval(Here, :(module UsesScopedValues using JiL, Base.ScopedValues end))
    @test include_string(Here.UsesScopedValues,
                         "(def p (ThreadLocalParameter 1)) (list (parameterize ((p 2)) (p)) (p))") == list(2, 1)
  end
  @testset "Modules do not affect each other" begin
    @test JiL.find_or_create_JiL_scope(Here) !== JiL.JiL_scope
    eval_jil("(module Redefines (def case 3) (def y case))")
    @test Here.Redefines.y == 3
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

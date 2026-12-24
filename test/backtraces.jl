include("helpers.jl")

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

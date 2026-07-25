#=
JiL-aware presentation of stack traces.

Frames that belong to JiL's own machinery (the runtime, the reader, and
the lowering, i.e., everything in this src directory) are noise in a
user's stack trace: the error message already says what went wrong, and
the first user frame says where. jil_scrub removes them and cleans up
the display of named lambdas (see lambda_name in ToJulia.jl), whose
closure types Julia would otherwise render as
(::var"#sign/lambda:23#...")(v::Int64).

install_jil_backtraces hooks this into the REPL by replacing the small
Base.scrub_repl_backtrace method that every REPL error display goes
through (the technique OhMyREPL and AbbreviatedStackTraces use; the
replacement replicates the original method's behavior, so it is
sensitive to changes in Base). It is installed automatically when JiL
is loaded in an interactive session; restore_julia_backtraces undoes
it. Non-interactive error printing and the programmatic stacktrace API
are never affected.
=#

using Base.StackTraces: StackFrame

export install_jil_backtraces, restore_julia_backtraces

const jil_src_dir = @__DIR__

jil_internal_frame(frame::StackFrame) =
  startswith(String(frame.file), jil_src_dir)

# A named-lambda frame reads better without its closure-type signature.
demangle_frame(frame::StackFrame) =
  occursin("lambda:", String(frame.func)) ?
    StackFrame(frame.func, frame.file, frame.line,
               nothing, frame.from_c, frame.inlined, frame.pointer) :
    frame

jil_scrub(bt::Vector{StackFrame}) =
  let filtered = StackFrame[demangle_frame(f) for f in bt if !jil_internal_frame(f)]
    # If nothing is left, the error is JiL's own problem: show everything.
    isempty(filtered) ? bt : filtered
  end

const backtraces_installed = Ref(false)

scrub_expr(extra_scrub) =
  # The body must mirror Base.scrub_repl_backtrace (base/client.jl).
  :(function scrub_repl_backtrace(bt)
      if bt !== nothing && !(bt isa Vector{Any}) # ignore our sentinel value types
        bt = bt isa Vector{StackFrame} ? copy(bt) : stacktrace(bt)
        # remove REPL-related frames from interactive printing
        eval_ind = findlast(frame -> !frame.from_c && startswith(String(frame.func), "__repl_entry"), bt)
        eval_ind === nothing || deleteat!(bt, eval_ind:length(bt))
        bt = $extra_scrub(bt)
      end
      return bt
    end)

install_jil_backtraces() = begin
  backtraces_installed[] && return nothing
  backtraces_installed[] = true
  Core.eval(Base, scrub_expr(jil_scrub))
  nothing
end

restore_julia_backtraces() = begin
  backtraces_installed[] || return nothing
  backtraces_installed[] = false
  Core.eval(Base, scrub_expr(identity))
  nothing
end

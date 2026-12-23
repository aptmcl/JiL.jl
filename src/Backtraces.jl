#=
JiL-aware presentation of stack traces and method errors.

Frames that belong to JiL's own machinery (the runtime, the reader, and
the lowering, i.e., everything in this src directory) are noise in a
user's stack trace: the error message already says what went wrong, and
the first user frame says where. jil_scrub removes them, and renders the
surviving JiL frames as s-expressions: a frame that Julia would print as
var"apply-twice"(f::var"#risky/lambda:7#...", x::Int64) is shown as
(apply-twice (:: f risky/lambda:7) (:: x Int64)).

install_jil_backtraces hooks this into the REPL by replacing the small
Base.scrub_repl_backtrace method that every REPL error display goes
through (the technique OhMyREPL and AbbreviatedStackTraces use; the
replacement replicates the original method's behavior, so it is
sensitive to changes in Base). It is installed automatically when JiL
is loaded in an interactive session; restore_julia_backtraces undoes
it. Non-interactive error printing and the programmatic stacktrace API
are never affected.

install_jil_error_hints additionally registers a MethodError hint that
restates failed calls involving JiL functions or JiL data in JiL syntax.
Hints are purely additive (Base.Experimental.register_error_hint), so
this is installed unconditionally.
=#

using Base.StackTraces: StackFrame

export install_jil_backtraces, restore_julia_backtraces

const jil_src_dir = @__DIR__

jil_internal_frame(frame::StackFrame) =
  startswith(String(frame.file), jil_src_dir)

#=
A frame counts as JiL's when its code was read from a .jil file or its
function was defined by a JiL form in the module of the frame, which covers
functions defined at the REPL.
=#
is_jil_frame(frame::StackFrame) =
  endswith(String(frame.file), ".jil") ||
  defined_in_jil(something(parentmodule(frame), Main), frame.func)

defined_in_jil(mod, name) =
  let scope = find_JiL_scope(mod)
    !isnothing(scope) && haskey(scope.defs, name)
  end

# Closure types of named lambdas (see lambda_name in ToJulia.jl) print as
# var"#sign/lambda:23#sign##0"; recover the readable name.
jil_type_name(T) =
  let s = string(T),
      m = match(r"^var\"#(.+?)#", s)
    isnothing(m) ? s : m.captures[1]
  end

# Depending on the Julia version, frames carry a MethodInstance directly
# or wrapped in a CodeInstance.
frame_method_instance(frame::StackFrame) =
  let l = frame.linfo
    l isa Core.MethodInstance ? l :
    l isa Core.CodeInstance && l.def isa Core.MethodInstance ? l.def :
    nothing
  end

#=
The JiL rendering of a method signature: (name (:: arg Type) ...), with
the type omitted when it is Any and (... arg) for varargs. Anything
unexpected (e.g. keyword-sorter methods) falls back to the Julia
rendering.
=#
sexpr_frame(mi::Core.MethodInstance, frame::StackFrame) =
  try
    let m = mi.def
      m isa Method || return frame
      let names = Base.method_argnames(m)[2:end],
          types = collect(Base.unwrap_unionall(mi.specTypes).parameters)[2:end],
          parts = String[string(m.name)]
        for (i, n) in enumerate(names)
          let t = i <= length(types) ? types[i] : Any,
              vararg = m.isva && i == length(names)
            push!(parts,
                  vararg ? "(... $n)" :
                  t === Any ? string(n) : "(:: $n $(jil_type_name(t)))")
          end
        end
        StackFrame(Symbol("(", join(parts, " "), ")"), frame.file, frame.line,
                   nothing, frame.from_c, frame.inlined, frame.pointer)
      end
    end
  catch
    frame
  end

# A named-lambda frame without method information (e.g. inlined) still
# reads better without its closure-type rendering.
demangle_frame(frame::StackFrame) =
  occursin("lambda:", String(frame.func)) ?
    StackFrame(frame.func, frame.file, frame.line,
               nothing, frame.from_c, frame.inlined, frame.pointer) :
    frame

jil_frame(frame::StackFrame) =
  let mi = frame_method_instance(frame)
    mi isa Core.MethodInstance && is_jil_frame(frame) ?
      sexpr_frame(mi, frame) :
      demangle_frame(frame)
  end

jil_scrub(bt::Vector{StackFrame}) =
  let filtered = StackFrame[jil_frame(f) for f in bt if !jil_internal_frame(f)]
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

####################################################################
# MethodError hints

jil_value_repr(x) =
  x isa Symbol ? string("'", x) : sprint(show, x)

involves_jil(f, args) =
  try
    defined_in_jil(parentmodule(f), nameof(f)) ||
    any(a -> a isa Union{List, Pair, Sourced, Keyword}, args)
  catch # e.g. functions without a name
    false
  end

jil_call_repr(f, args) =
  string("(", join([string(nameof(f)), [jil_value_repr(a) for a in args]...], " "), ")")

const error_hints_installed = Ref(false)

install_jil_error_hints() = begin
  error_hints_installed[] && return nothing
  error_hints_installed[] = true
  Base.Experimental.register_error_hint(MethodError) do io, exc, argtypes, kwargs
    if involves_jil(exc.f, exc.args)
      print(io, "\nIn JiL syntax, the failed call was ", jil_call_repr(exc.f, exc.args), ".")
    end
  end
  nothing
end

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
through (the technique OhMyREPL and AbbreviatedStackTraces use). The
replacement calls the previous method, whatever it is, in the world where
it was not yet replaced. It is installed automatically when JiL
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
method_instance(info) = nothing
method_instance(info::Core.MethodInstance) = info
method_instance(info::Core.CodeInstance) = method_instance(info.def)

#=
The JiL rendering of a method signature: (name (:: arg Type) ...), with
the type omitted when it is Any and (... arg) for varargs. Anything
unexpected (e.g. keyword-sorter methods) falls back to the Julia
rendering.
=#
sexpr_frame(mi::Core.MethodInstance, frame::StackFrame) =
  try
    renamed_frame(frame, method_signature(mi.def, mi.specTypes))
  catch
    frame
  end

# The toplevel code has a module instead of a method
method_signature(m::Method, spec_types) =
  let names = Base.method_argnames(m)[2:end],
      types = collect(Base.unwrap_unionall(spec_types).parameters)[2:end],
      parameter(i, name) =
        let type = get(types, i, Any)
          m.isva && i == length(names) ? "(... $name)" :
          type === Any ? string(name) :
          "(:: $name $(jil_type_name(type)))"
        end
    Symbol("(", join([string(m.name); map(parameter, eachindex(names), names)], " "), ")")
  end

# Without the method, Julia shows the name of the frame as it is.
renamed_frame(frame, name) =
  StackFrame(name, frame.file, frame.line, nothing, frame.from_c, frame.inlined, frame.pointer)

# A named-lambda frame without method information (e.g. inlined) still
# reads better without its closure-type rendering.
demangle_frame(frame::StackFrame) =
  occursin("lambda:", String(frame.func)) ? renamed_frame(frame, frame.func) : frame

jil_frame(frame::StackFrame) =
  let mi = method_instance(frame.linfo)
    !isnothing(mi) && is_jil_frame(frame) ?
      sexpr_frame(mi, frame) :
      demangle_frame(frame)
  end

jil_scrub(bt::Vector{StackFrame}) =
  let filtered = StackFrame[jil_frame(f) for f in bt if !jil_internal_frame(f)]
    # If nothing is left, the error is JiL's own problem: show everything.
    isempty(filtered) ? bt : filtered
  end

const backtraces_installed = Ref(false)

# The world where Base.scrub_repl_backtrace still has the method that was replaced.
const previous_scrub_world = Ref{UInt}(0)

scrub_expr(extra_scrub, world) =
  :(scrub_repl_backtrace(bt) =
      $extra_scrub($(Base.invoke_in_world)($world, scrub_repl_backtrace, bt)))

# The previous method returns some values that are not backtraces, e.g., nothing.
jil_scrub(bt) = bt

"""
    install_jil_backtraces()

Make the REPL show the functions of JiL as s-expressions in the stack traces and hide the internal ones.

This is automatic in interactive sessions. See [`restore_julia_backtraces`](@ref).
"""
install_jil_backtraces() = begin
  backtraces_installed[] && return nothing
  backtraces_installed[] = true
  previous_scrub_world[] = Base.get_world_counter()
  Core.eval(Base, scrub_expr(jil_scrub, previous_scrub_world[]))
  nothing
end

"""
    restore_julia_backtraces()

Make the REPL show again the stack traces of Julia.
"""
restore_julia_backtraces() = begin
  backtraces_installed[] || return nothing
  backtraces_installed[] = false
  Core.eval(Base, scrub_expr(identity, previous_scrub_world[]))
  nothing
end

####################################################################
# MethodError hints

jil_value_repr(x) = sprint(show, x)
jil_value_repr(x::Symbol) = string("'", x)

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

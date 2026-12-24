
export with, ThreadLocalParameter
using Base.ScopedValues: ScopedValues, ScopedValue

#=
Names that JiL and Base define differently. If JiL exported them, they would be
ambiguous after `using JiL`, making them unusable even in Julia code. Therefore,
they are not exported, so Julia code sees the ones in Base. In JiL code, the
compiler wraps these names with jil_version, which replaces the ones in Base by the
ones in JiL and preserves all others, e.g., those defined by the user.
=#
const names_shared_with_base = (:floor, :round, :truncate, :display, :write, :values, :rationalize)

# JiL only gives a different meaning to some calls, e.g., (write "a"), whose methods are
# defined in Library.jl. The others are just Julia's.
for name in setdiff(names_shared_with_base, (:values,))
  @eval $name(args...; kwargs...) = Base.$name(args...; kwargs...)
end
function values end

jil_version(value) = value
for name in names_shared_with_base
  @eval jil_version(::typeof(Base.$name)) = $name
end

#=
In JiL, a comparison accepts any number of arguments. As Julia code might depend on the
identity of these functions, e.g., in methods for typeof(<), they are only replaced when
they are called, either by the compiler or by apply. The calls with one or two arguments
are the same in Julia, e.g., (< 2) is a function.
=#
const comparison_names = (:<, :>, :<=, :>=, :≤, :≥)

struct Chained{F} <: Function
  op::F
end

(c::Chained)(args...) = chained(c.op, args...)

chained(op) = true
chained(op, a) = true
chained(op, a, b) = op(a, b)
chained(op, a, b, c) = op(a, b) && op(b, c)
# Not recursive because (apply < l) might have thousands of arguments.
chained(op, a, b, c, d...) =
  let args = (c, d...)
    chained(op, a, b, c) && all(i -> op(args[i], args[i + 1]), 1:length(args)-1)
  end

variadic(f) = f
for op in (<, >, <=, >=)
  @eval variadic(::typeof($op)) = $(Chained(op))
end

#=
A parameter has a value that parameterize replaces during a computation, including the
tasks that it starts. The Ref allows (p value), which changes the current value. The
converter is applied to all values.
=#
struct Parameter{T,F}
  binding::ScopedValue{Base.RefValue{T}}
  converter::F
  Parameter{T}(value, converter=identity) where {T} =
    new{T,typeof(converter)}(ScopedValue(Ref{T}(converter(value))), converter)
end

# Parameter{Int}(1) only accepts integers, but the compiler knows the type of its value.
Parameter(value, converter=identity) = Parameter{Any}(value, converter)

"""
The previous name of the type of the parameters, e.g., `ThreadLocalParameter(1)`.

The value of a parameter depends on the task, and not on the thread. See [`with`](@ref). In JiL, use
`make-parameter` and `parameterize`.
"""
const ThreadLocalParameter = Parameter # The previous name

(p::Parameter)() = p.binding[][]
(p::Parameter)(value) = p.binding[][] = p.converter(value)

Base.show(io::IO, p::Parameter) = print(io, "Parameter(", repr(p()), ")")

"""
    with(f, parameter, value, ...)

Call `f` while each parameter has the value that follows it. Besides the ones of JiL, a
parameter is anything where `p()` is the current value and `p(value)` changes it.
"""
with(f, parameters_and_values...) = with_bindings(f, new_bindings(parameters_and_values...)...)

# The usual case. It only selects one method at run time when the parameter is not a constant,
# which is 4 times faster. Without F, Julia would not specialize it for each f.
with(f::F, p, value) where {F} = with_binding(f, new_binding(p, value)...)

# Recursive, so that the compiler knows the type of each binding. All values are converted
# before the first one is bound.
new_bindings() = ()
new_bindings(p, value, others...) = (new_binding(p, value), new_bindings(others...)...)

new_binding(p, value) = p => value
new_binding(p::Parameter{T}, value) where {T} = p.binding => Ref{T}(p.converter(value))

with_bindings(f) = f()
with_bindings(f, binding, others...) = with_binding(() -> with_bindings(f, others...), binding...)

with_binding(f, scoped::ScopedValue, value) = ScopedValues.with(f, scoped => value)
with_binding(f, p, value) =
  let previous = p()
    p(value)
    try
      f()
    finally
      p(previous)
    end
  end

const var"*print-readably*" = Parameter(false)

const var"*print-escape*" = Parameter(true)

const var"*print-level*" = Parameter(nothing)

const var"*print-length*" = Parameter(nothing)

#=
The JiL error object, in the R7RS mold: a message plus irritants (a list,
but typed Any because lists are defined after this file is included; the
one-argument form uses an empty tuple for the same reason). Raised with
(raise (JiLError msg irritants)); the error-object? protocol in Boot2.jil
also accepts Julia exceptions, so JiL code can inspect either kind.
=#
export JiLError

"""
    JiLError(message, irritants=())

An error with a message and a list of the values that caused it.

The functions `error-object-message` and `error-object-irritants` return these.
"""
struct JiLError <: Exception
  msg::String
  irritants::Any
end

JiLError(msg::AbstractString) = JiLError(String(msg), ())

Base.showerror(io::IO, e::JiLError) = begin
  print(io, e.msg)
  for irritant in e.irritants
    print(io, " ")
    irritant isa Symbol ? print(io, "'", irritant) : show(io, irritant)
  end
end


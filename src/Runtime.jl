
export with, ThreadLocalParameter

#=
Names that JiL and Base define differently. If JiL exported them, they would be
ambiguous after `using JiL`, making them unusable even in Julia code. Therefore,
they are not exported, so Julia code sees the ones in Base. In JiL code, the
compiler wraps these names with jil_version, which replaces the ones in Base by the
ones in JiL and preserves all others, e.g., those defined by the user.
=#
const names_shared_with_base = (:floor, :round, :truncate, :display, :write, :values)

# JiL only gives a different meaning to calls with one argument, e.g., (write "a"),
# and these methods are defined in the Boot files. The others are just Julia's.
for name in setdiff(names_shared_with_base, (:values,))
  @eval $name(args...; kwargs...) = Base.$name(args...; kwargs...)
end
function values end

jil_version(value) = value
for name in names_shared_with_base
  @eval jil_version(::typeof(Base.$name)) = $name
end

function with(f, p, newvalue)
  oldvalue = p()
  p(newvalue)
  try
    f()
  finally
    p(oldvalue)
  end
end

with(f, p, newvalue, others...) =
  with(p, newvalue) do
    with(f, others...)
  end

# Mutable just to have identity: parameters are keys of the task-local storage,
# and immutable ones with the same initial value would be the same key.
mutable struct ThreadLocalParameter{T}
  const value::T
end

(p::ThreadLocalParameter{T})() where T = get(task_local_storage(), p, p.value)::T
(p::ThreadLocalParameter{T})(newvalue::T) where T = task_local_storage(p, newvalue)::T


const var"*print-readably*" = ThreadLocalParameter{Bool}(false)

const var"*print-escape*" = ThreadLocalParameter{Bool}(true)

const var"*print-level*" = ThreadLocalParameter{Union{Int,Nothing}}(nothing)

const var"*print-length*" = ThreadLocalParameter{Union{Int,Nothing}}(nothing)

#=
The JiL error object, in the R7RS mold: a message plus irritants (a list,
but typed Any because lists are defined after this file is included; the
one-argument form uses an empty tuple for the same reason). Raised with
(raise (JiLError msg irritants)); the error-object? protocol in Boot2.jil
also accepts Julia exceptions, so JiL code can inspect either kind.
=#
export JiLError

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



export with, ThreadLocalParameter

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


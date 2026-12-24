#=
Sourced is the compile-time syntax representation: a compound form (a Cons
produced by the reader) annotated with its source location. It exists only
between the reader and the lowering to Julia: quoted forms are deep-stripped
when they become runtime data, so runtime lists never carry locations.

The list API is transparent over the wrapper, so JiL macros can treat
Sourced forms as plain lists. Forms spliced by a macro into its expansion
keep their wrappers, which is how source locations flow through
macroexpansion; fresh forms built by the macro have no wrapper and fall
back to the location of the macro call site (see with_loc in ToJulia.jl).

Atoms are never wrapped, and the reader wraps whole forms, not cells, so
the tail cells of a Sourced form are plain conses while nested compound
subforms carry their own wrappers.
=#

export Sourced, sourced, unsourced, sourced_loc, strip_sourced

struct Sourced{E} <: List{E}
  form::Cons{E}
  loc::LineNumberNode
end

sourced(form::Cons, loc::LineNumberNode) = Sourced(form, loc)
sourced(form, loc::LineNumberNode) = form

unsourced(s::Sourced) = getfield(s, :form)
unsourced(x) = x

sourced_loc(s::Sourced) = getfield(s, :loc)
sourced_loc(x) = nothing

# Needed to cons onto a Sourced when that widens the element type.
Base.convert(::Type{List{T}}, s::Sourced) where {T} = convert(List{T}, unsourced(s))

# Deep removal of the wrappers, for forms that become runtime data.
strip_sourced(s::Sourced) = strip_sourced(unsourced(s))
strip_sourced(c::Cons) = prepend(map(strip_sourced, collect(Any, c)), Nil{eltype(c)}())
strip_sourced(p::Pair) =
  let a = strip_sourced(p.car), d = strip_sourced(p.cdr)
    a === p.car && d === p.cdr ? p : cons(a, d)
  end
strip_sourced(v::Vector) =
  all(i -> isassigned(v, i), eachindex(v)) ? # Macros might create vectors without values
    let elts = Any[strip_sourced(e) for e in v]
      all(i -> identical(elts[i], v[i]), eachindex(v)) ? v : vector_from(elts)
    end :
    v
strip_sourced(x) = x

# The wrapper is transparent for the list API.
Base.getproperty(s::Sourced, f::Symbol) =
  f === :form || f === :loc ? getfield(s, f) : getproperty(unsourced(s), f)

head(s::Sourced) = head(unsourced(s))
tail(s::Sourced) = tail(unsourced(s))
Base.isempty(s::Sourced) = isempty(unsourced(s))
Base.iterate(s::Sourced) = iterate(unsourced(s))
Base.iterate(s::Sourced, state::Nil) = nothing
Base.iterate(s::Sourced, state::Cons) = iterate(unsourced(s), state)
Base.length(s::Sourced) = length(unsourced(s))
Base.getindex(s::Sourced, i) = getindex(unsourced(s), i)
Base.first(s::Sourced) = first(unsourced(s))
Base.last(s::Sourced) = last(unsourced(s))
Base.reverse(s::Sourced) = reverse(unsourced(s))
Base.show(io::IO, s::Sourced) = show(io, unsourced(s))

==(x::Sourced, y::Sourced) = unsourced(x) == unsourced(y)
# Accepting any type would invalidate the code that Julia already compiled for ==.
==(x::Sourced, y::List) = unsourced(x) == y
==(x::List, y::Sourced) = x == unsourced(y)

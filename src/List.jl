export List, Nil, Cons, list, cons, nil, head, tail

abstract type Tree{L,R} end

"""
A list with elements of type `E`, which is either [`Nil`](@ref) or [`Cons`](@ref).

Lists are immutable. They can be iterated and used with `length`, `map`, `filter`, `reverse`, etc.
"""
abstract type List{E} <: Tree{E,List{E}} end

"""
The empty list. See [`nil`](@ref).
"""
struct Nil{E} <: List{E} end

"""
A non-empty list, with its first element and the list of the others. See [`cons`](@ref).
"""
struct Cons{E} <: List{E}
  head::E
  tail::List{E}
end

"""
The empty list.
"""
const nil = Nil{Union{}}()

"""
    cons(first, rest)

Return the list with the element `first` followed by the ones of the list `rest`. If `rest` is not a
list, return a pair.

# Example
```julia
cons(1, list(2, 3)) # (1 2 3)
cons(1, 2) # (1 . 2)
```
"""
cons(h::F, t::List{E}) where {E,F<:E} = Cons{E}(h, t)
cons(h::F, t::List{E}) where {E,F} =
  let Type = typejoin(F, E)
    Cons{Type}(h, t)
  end

struct Pair{A,D} <: Tree{A,D}
  car::A
  cdr::D
end

cons(a::A, d::D) where {A,D} = Pair(a, d)

Base.convert(::Type{List{T1}}, l::Nil{T2}) where {T1, T2 <: T1} = Nil{T1}()
Base.convert(::Type{List{T1}}, l::Cons{T2}) where {T1, T2 <: T1} =
  T1 === T2 ? l : prepend(T1, collect(l), Nil{T1}())
Base.convert(::Type{List}, t::Tuple) = list(t...)


Base.isempty(lst::Nil) = true
Base.isempty(lst::Cons) = false

Base.firstindex(lst::List) = 1
Base.lastindex(lst::List) = length(lst)

Base.getindex(lst::Nil, i) = throw(BoundsError(lst, i))
Base.getindex(lst::Cons, i) =
  begin
    for (j, e) in enumerate(lst)
      j == i && return e
    end
    throw(BoundsError(lst, i))
  end

Base.eltype(lst::List{T}) where {T} = T

"""
    list(elements...)
    list(generator)

Return the list of the elements.

# Example
```julia
list(1, 2, 3) # (1 2 3)
list(x^2 for x in 1:3) # (1 4 9)
```
"""
list(elts...) =
  let l = nil
    for i = length(elts):-1:1
      l = cons(elts[i], l)
    end
    l
  end

# Not collect, as it trusts the length of the source, which might change meanwhile.
list(gen::Base.Generator) = prepend(foldl(push!, gen; init=Any[]), nil)

# For the sources that are lists, which are immutable.
list_from_lists(gen) = prepend(collect(gen), nil)

#=
The operations on lists must not recurse on the tail: Julia does not optimize tail calls,
so they would overflow the stack for lists with some tens of thousands of elements.
=#

# The list with the elements followed by the tail, just like consing them one by one.
prepend(elts, tail) = foldl((l, e) -> cons(e, l), Iterators.reverse(elts); init=tail)
prepend(elts, tail::List) =
  isempty(elts) ? tail : prepend(joined_eltype(elts, eltype(tail)), elts, tail)

# Knowing the type of the elements avoids converting the list each time it changes.
prepend(::Type{T}, elts, tail) where {T} =
  let l::List{T} = convert(List{T}, tail)
    for e in Iterators.reverse(elts)
      l = Cons{T}(e, l)
    end
    l
  end

# The type of the elements computed by successive conses.
joined_eltype(elts, T) =
  isconcretetype(eltype(elts)) ?
    joined_type(eltype(elts), T) :
    foldl((T, e) -> joined_type(typeof(e), T), Iterators.reverse(elts); init=T)

joined_type(F, E) = F <: E ? E : typejoin(F, E)

"""
    head(l)

Return the first element of the list or pair `l`. It is an error if the list is empty.
"""
head(x::Cons{E}) where {E} = x.head::E
"""
    tail(l)

Return the list `l` without its first element, or the second element of the pair `l`.
"""
tail(x::Cons{E}) where {E} = x.tail::List{E}
head(x::Nil) = error("head applied to an empty list")
tail(x::Nil) = error("tail applied to an empty list")
head(x::Pair{A,D}) where {A,D} = x.car::A
tail(x::Pair{A,D}) where {A,D} = x.cdr::D

Base.first(x::Cons) = x.head
Base.iterate(l::List, ::Nil) = nothing
Base.iterate(l::List, state::Cons = l) = state.head, unsourced(state.tail)

Base.reverse(l::Nil{T}) where {T} = l
Base.reverse(l::Cons{T}) where {T} = 
  let lr = Nil{T}()
    for e in l
      lr = Cons(e, lr)
    end
    lr
  end

import Base.==
==(x::Nil, y::Nil) = true
==(x::Cons, y::Cons) = same_elements(==, x, y)
==(x::Pair, y::Pair) = (x.car == y.car) && (x.cdr == y.cdr)

same_elements(same, x, y) =
  begin
    while x isa Cons && y isa Cons
      same(x.head, y.head) || return false
      x, y = unsourced(x.tail), unsourced(y.tail)
    end
    isempty(x) && isempty(y)
  end

# Lists can be keys of dictionaries, where equal keys must have the same hash. The
# definitions in Base also overflow the stack, as they treat a list as a nested structure.
Base.isequal(x::List, y::List) = same_elements(isequal, unsourced(x), unsourced(y))
Base.isequal(x::Pair, y::Pair) = isequal(x.car, y.car) && isequal(x.cdr, y.cdr)
Base.hash(l::List, h::UInt) = foldl((h, e) -> hash(e, h), l; init=hash(:JiLList, h))
Base.hash(p::Pair, h::UInt) = hash(p.cdr, hash(p.car, hash(:JiLPair, h)))

# The same as ===, which overflows the stack when it compares long lists.
identical(x, y) = x === y
identical(x::Cons{E}, y::Cons{E}) where {E} =
  begin
    while x isa Cons{E} && y isa Cons{E}
      identical(x.head, y.head) || return false
      x, y = x.tail, y.tail
    end
    x === y
  end

Base.show(io::IO, ::Nil) = print(io, "()")
Base.show(io::IO, l::Union{Cons, Pair}) = print_list(e -> show_maybe_symbol(io, e), io, l)

show_maybe_symbol(io, e) = show(io, e)
show_maybe_symbol(io, e::Symbol) = print(io, e)

# A loop, as a recursion on the tail would overflow the stack.
print_list(print_element, io, l) =
  begin
    print(io, "(")
    print_element(head(l))
    let rest = unsourced(tail(l))
      while rest isa Union{Cons, Pair}
        print(io, " ")
        print_element(head(rest))
        rest = unsourced(tail(rest))
      end
      if !(rest isa Nil)
        print(io, " . ")
        print_element(rest)
      end
    end
    print(io, ")")
  end

Base.length(l::Nil) = 0
Base.length(l::Cons) =
  let n = 0
    for i in l
      n += 1
    end
    n
  end

Base.last(l::Cons) = foldl((_, e) -> e, l)

# The function might be any callable object, e.g., a generic function of the object system.
Base.map(f, lst::List) = list_from_lists(f(e) for e in lst)
Base.map(f, lst::List, lsts::List...) = list_from_lists(f(es...) for es in zip(lst, lsts...))
Base.filter(f, lst::List) = list_from_lists(e for e in lst if f(e))

# The elements keep their types, while the vectors of Julia convert, e.g., 1 and 2.5 to floats.
# The type is computed separately because [e for e in elts] takes much longer to compile.
vector_from(elts) =
  let elts = collect(Any, elts)
    convert(Vector{isempty(elts) ? Any : foldl(widened, elts; init=Union{})}, elts)
  end

widened(T, e) = e isa T ? T : Base.promote_typejoin(T, typeof(e))

Base.cat(lst::List, lsts::List...) =
  let T = eltype(lst),
      n = length(lst)
    for l in lsts
      T2 = eltype(l)
      T = typejoin(T, T2)
      n += length(l)
    end
    elems = Vector{T}(undef, n)
    i = 1
    for e in lst
      elems[i] = e
      i += 1
    end
    for lst in lsts
      for e in lst
      elems[i] = e
      i += 1
      end
    end
    let l = Nil{T}()
      for i = i-1:-1:1
        l = cons(elems[i], l)
      end
      l
    end
  end

# Lists can be converted to Arrays
Base.convert(::Type{Array{S,1}}, l::List{T}) where {S, T <: S} = collect(T, l)

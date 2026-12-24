#=
The functions of the library that depend on the types of their arguments. The others are
in the Boot files.
=#

# Exact numbers

# The same number that the reader gives to the prefix #e.
"""
    exact(x)

Return the integer or the fraction with the same value as the number `x`, e.g., `3//2` for `1.5`.
"""
exact(x::Union{Integer, Rational}) = x
exact(x::Number) = Int(x)
exact(x::AbstractFloat) =
  isinteger(x) && abs(x) < 2.0^62 ? Int(x) :
  isfinite(x) ? smallest(reduce_fraction(Rational{BigInt}(x))) :
  throw(ArgumentError("$x does not have an exact value"))

#=
The results are integers and their type only depends on the type of the argument. Otherwise,
it would not be possible to compile them to fast code. Other kinds of arguments use the
methods in Base, including the ones that the user adds.
=#
floor(x::Real) = to_integer(Base.floor, x)
round(x::Real) = to_integer(Base.round, x)
truncate(x::Real) = to_integer(trunc, x)
"""
    ceiling(x)

Return the smallest integer that is not less than the number `x`. It is an integer even when `x` is a float.
"""
ceiling(x) = to_integer(ceil, x)

# In Scheme, the tolerance is not a keyword argument.
rationalize(x::Number, y::Real) = Base.rationalize(x; tol=y)

to_integer(f, x) = f(Int, x)
to_integer(f, x::Integer) = x
to_integer(f, x::Rational{T}) where {T} = f(T, x)
to_integer(f, x::BigFloat) = f(BigInt, x)

# Numbers and strings

# The syntax is the one of the numbers in JiL code. The result is false for all other strings.
string_to_number(str, base) =
  let text = String(str)
    @something(startswith(text, '#') ? prefixed_number(text[2:end]) : number(text; base),
               get(special_floats, text, nothing),
               Some(false))
  end

const special_floats = filter(((text, value),) -> value isa AbstractFloat, constants)

number_to_string(n::Integer, base) = string(n; base)
number_to_string(n::Rational, base) =
  isone(denominator(n)) ?
    number_to_string(numerator(n), base) :
    string(number_to_string(numerator(n), base), "/", number_to_string(denominator(n), base))
number_to_string(n::Number, base) =
  base == 10 ?
    decimal_text(n) :
    throw(ArgumentError("the radix $base can only be used with exact numbers"))

decimal_text(n) = string(n)
decimal_text(n::AbstractFloat) =
  isnan(n) ? "+nan.0" :
  isinf(n) ? (n > 0 ? "+inf.0" : "-inf.0") :
  string(n)
decimal_text(n::Float32) = isfinite(n) ? repr(n) : decimal_text(Float64(n)) # The exponent shows the type

# Printing: display shows the text of strings, characters and symbols, and write shows them
# with the syntax that they have in JiL code.

display(x) = print(x)
display(l::Union{Cons, Sourced, Pair}) = print_list(display, stdout, l)
display(v::Vector) = print_vector(display, v)

write(x) = show(x)
write(l::Union{Cons, Sourced, Pair}) = print_list(write, stdout, l)
write(v::Vector) = print_vector(write, v)
write(n::Union{AbstractFloat, Rational, Unsigned}) = print(number_to_string(n, 10))
write(str::AbstractString) = print('"', escape_string(str, '"'), '"')
write(ch::Char) = print("#\\", character_name(ch))
write(name::Symbol) = has_plain_syntax(String(name)) ? print(name) : print("#{", name, "}#")

print_vector(print_element, v) =
  begin
    print("#(")
    for i in eachindex(v)
      i > 1 && print(" ")
      isassigned(v, i) ? print_element(v[i]) : print("#undef")
    end
    print(")")
  end

character_name(ch) =
  get(written_character_names, ch) do
    isprint(ch) || !isvalid(ch) ? string(ch) : "x" * string(codepoint(ch), base=16)
  end

# Some characters have several names. These are the ones of R7RS.
const written_character_names =
  Dict(character_names[name] => name
       for name in ("alarm", "backspace", "delete", "escape", "newline", "null", "return", "space", "tab"))

# Whether the reader returns the symbol with this text, instead of, e.g., a number.
has_plain_syntax(text) =
  !isempty(text) && !startswith(text, '#') && !any(is_delimiter, text) &&
  !haskey(constants, text) && isnothing(number(text)) && !occursin(number_regex, text)

#=
The reader turns text into forms: lists, whose locations are recorded (see Sourced.jl), and
atoms. Errors carry a location, so that the parser hook can report them just like Julia's
syntax errors.
=#

# Just like in an IO, the functions that read from a Reader advance its position.
mutable struct Reader
  const text::String
  const filename::Symbol
  const labels::Dict{String,Any} # The forms with datum labels, e.g., #0=(a b)
  offset::Int # The index of the next character
  line::Int
end

Reader(text, offset, filename, line) =
  Reader(text, Symbol(filename), Dict{String,Any}(), offset, line)

#=
The head is the one of the expression that represents the error in Julia: :error or, when
more text might solve the problem, :incomplete, which makes the REPL ask for that text.
=#
struct ReadError <: Exception
  head::Symbol
  msg::String
  loc::LineNumberNode
end

Base.showerror(io::IO, e::ReadError) =
  print(io, "ParseError: ", e.loc.file, ":", e.loc.line, ": ", e.msg)

location(r::Reader, line=r.line) = LineNumberNode(line, r.filename)

read_error(r, msg, line=r.line) = throw(ReadError(:error, msg, location(r, line)))
incomplete_error(r, msg, line=r.line) = throw(ReadError(:incomplete, "incomplete: $msg", location(r, line)))

# Characters

Base.eof(r::Reader) = r.offset > ncodeunits(r.text)

# The prefix is a string, a character or a collection of characters, but not a regex, whose
# matching takes time proportional to the rest of the text.
looking_at(r::Reader, prefix) = startswith(SubString(r.text, r.offset), prefix)

newlines(text, from, to) = count(==(UInt8('\n')), view(codeunits(text), from:to-1))

# The text up to, but not including, the index, which becomes the current position.
read_until(r::Reader, index) =
  let start = r.offset
    r.line += newlines(r.text, start, index)
    r.offset = index
    SubString(r.text, start, prevind(r.text, index))
  end

read_while(pred, r::Reader) =
  read_until(r, something(findnext(!pred, r.text, r.offset), ncodeunits(r.text) + 1))

read_char(r::Reader) = only(read_until(r, nextind(r.text, r.offset)))

is_whitespace(ch) = isspace(ch)
is_delimiter(ch) = is_whitespace(ch) || ch in "()[]'\"`,;"

read_atom_text(r) = read_while(!is_delimiter, r)

# Comments

# The index after the block comment whose content starts at the index, if it has an end.
block_comment_end(text, index, marks=r"\|#|#\|") =
  let depth = 1
    while depth > 0
      let mark = findnext(marks, text, index)
        isnothing(mark) && return nothing
        depth += text[first(mark)] == '#' ? 1 : -1
        index = last(mark) + 1
      end
    end
    index
  end

skip_block_comment(r) =
  let stop = block_comment_end(r.text, r.offset + ncodeunits("#|"))
    isnothing(stop) ? incomplete_error(r, "unterminated block comment") : read_until(r, stop)
  end

skip_datum_comment(r) =
  begin
    read_until(r, r.offset + ncodeunits("#;"))
    read_form(r)
  end

skip_trivia(r) =
  while !eof(r)
    if looking_at(r, ';')
      read_while(!=('\n'), r)
    elseif looking_at(r, "#|")
      skip_block_comment(r)
    elseif looking_at(r, "#;")
      skip_datum_comment(r)
    elseif isempty(read_while(is_whitespace, r))
      break
    end
  end

#=
Tokens. The ones that belong to the structure of the forms have their own types, so they are
not mistaken for data. All others are data.
=#
abstract type Delimiter end

struct Opener <: Delimiter
  char::Char
  closer::Char
end

struct Closer <: Delimiter
  char::Char
end

struct Dot <: Delimiter end
struct EndOfInput <: Delimiter end

const delimiters = Dict(
  '(' => Opener('(', ')'), ')' => Closer(')'),
  '[' => Opener('[', ']'), ']' => Closer(']'))

read_token(r) =
  begin
    skip_trivia(r)
    if eof(r)
      EndOfInput()
    elseif !is_delimiter(r.text[r.offset]) && !looking_at(r, '#')
      atom(read_atom_text(r), r)
    else
      let ch = read_char(r)
        ch == '#' ? read_dispatch(r) :
        ch == '"' ? read_string(r) :
        ch == '\'' ? list(:quote, read_form(r)) :
        ch == '`' ? list(:quasiquote, read_form(r)) :
        ch == ',' ? read_unquote(r) :
        delimiters[ch]
      end
    end
  end

read_unquote(r) =
  looking_at(r, '@') ?
    (read_char(r); list(Symbol("unquote-splicing"), read_form(r))) :
    list(:unquote, read_form(r))

# Forms

# The form that starts with the token that was just read.
form(token, r) = token
form(token::Opener, r) =
  let loc = location(r)
    sourced(read_list(r, token), loc)
  end
form(token::Closer, r) = read_error(r, "unexpected `$(token.char)`")
form(token::Dot, r) = Symbol(".")
form(token::EndOfInput, r) = incomplete_error(r, "premature end of input")

read_form(r) = form(read_token(r), r)

#=
Distinguishes hitting the end of the input (e.g., after a trailing comment) from reading an
actual value: no form should be produced in that case.
=#
const reader_eof = gensym("reader_eof")

toplevel_form(token, r) = form(token, r)
toplevel_form(token::EndOfInput, r) = reader_eof

# The form that starts at the offset, and the offset of the text that follows it.
lisp_read(text, offset=1, filename="nofile", line=1) =
  let r = Reader(text, offset, filename, line)
    (toplevel_form(read_token(r), r), r.offset)
  end

ends_list(token, elts) = false
ends_list(token::Union{Closer,EndOfInput}, elts) = true
# In (. inst field), the dot is the operator.
ends_list(token::Dot, elts) = !isempty(elts)

# This is a loop, and not a recursive function, because of the stack that long lists need.
read_list(r, opener) =
  let line = r.line,
      elts = [],
      token = read_token(r)
    while !ends_list(token, elts)
      push!(elts, form(token, r))
      token = read_token(r)
    end
    read_list_end(token, r, elts, opener, line)
  end

read_list_end(token::Dot, r, elts, opener, line) =
  let tail = read_form(r)
    check_closer(read_token(r), r, opener, line)
    prepend(elts, tail)
  end
read_list_end(token, r, elts, opener, line) =
  begin
    check_closer(token, r, opener, line)
    prepend(elts, nil)
  end

check_closer(token::Closer, r, opener, line) =
  token.char == opener.closer ||
    read_error(r, "expected `$(opener.closer)` to close the `$(opener.char)` in line $line, but got `$(token.char)`")
check_closer(token::EndOfInput, r, opener, line) =
  incomplete_error(r, "premature end of input: the `$(opener.char)` in line $line is not closed", line)
check_closer(token, r, opener, line) =
  read_error(r, "expected `$(opener.closer)` after the form that follows the dot")

# Atoms

const constants = Dict{String,Any}(
  "." => Dot(),
  "true" => true,
  "false" => false,
  "+inf.0" => Inf,
  "-inf.0" => -Inf,
  "+nan.0" => NaN,
  "-nan.0" => NaN)

# The syntax of numbers that might not have a value, e.g., 1e400 and 0/0.
const number_regex = r"\A[+-]?(?:[0-9]+/[0-9]+|(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+)(?:[esfdlESFDL][+-]?[0-9]+)?)\z"

# Complex numbers are read as symbols. See https://github.com/JuliaLang/julia/issues/22250
atom(text, r) =
  get(constants, text) do
    @something(number(text),
               occursin(number_regex, text) ?
                 read_error(r, "the number `$text` cannot be represented") :
                 Symbol(text))
  end

# Syntax that starts with #

read_dispatch(r) =
  looking_at(r, '(') ? read_vector(r) :
  looking_at(r, '\'') ? (read_char(r); list(:syntax, read_form(r))) :
  looking_at(r, '\\') ? (read_char(r); read_character(r)) :
  looking_at(r, '{') ? (read_char(r); read_extended_symbol(r)) :
  looking_at(r, ':') ? (read_char(r); read_keyword(r)) :
  looking_at(r, '0':'9') ? read_labeled(r) :
  let text = read_atom_text(r)
    text in ("t", "true") ? true :
    text in ("f", "false") ? false :
    @something(prefixed_number(text), read_error(r, "invalid syntax `#$text`"))
  end

read_vector(r) =
  let line = r.line,
      elts = read_list(r, delimiters[read_char(r)])
    elts isa List ? vector_from(elts) : read_error(r, "a vector cannot have a dot", line)
  end

const character_names = Dict(
  "alarm" => '\a',
  "backspace" => '\b',
  "delete" => '\x7f',
  "escape" => '\e',
  "linefeed" => '\n',
  "newline" => '\n',
  "nul" => '\0',
  "null" => '\0',
  "page" => '\f',
  "return" => '\r',
  "rubout" => '\x7f',
  "space" => ' ',
  "tab" => '\t')

# Only a letter can start a name, so #\( and #\1 are always a single character.
read_character(r) =
  eof(r) ?
    incomplete_error(r, "premature end of input in a character") :
    let ch = read_char(r),
        name = isletter(ch) ? ch * read_atom_text(r) : string(ch)
      length(name) == 1 ? ch :
      @something(named_character(name), read_error(r, "unknown character `#\\$name`"))
    end

named_character(name) =
  let code = startswith(name, 'x') ? tryparse(UInt32, name[2:end], base=16) : nothing
    isnothing(code) ? get(character_names, name, nothing) :
    isvalid(Char, code) ? Char(code) :
    nothing
  end

read_extended_symbol(r) =
  let stop = findnext("}#", r.text, r.offset)
    isnothing(stop) ?
      incomplete_error(r, "unterminated symbol") :
      let name = read_until(r, first(stop))
        read_until(r, last(stop) + 1)
        Symbol(name)
      end
  end

read_keyword(r) =
  let name = read_atom_text(r)
    isempty(name) ? read_error(r, "expected a name after `#:`") : Keyword(Symbol(name))
  end

# Datum labels: #0=form names a form of the same toplevel form, and #0# refers to it.
read_labeled(r) =
  let label = read_while(isdigit, r)
    if looking_at(r, '=')
      read_char(r)
      let value = read_form(r)
        haskey(r.labels, label) ?
          read_error(r, "the label `#$label=` was already used") :
          (r.labels[label] = value)
      end
    elseif looking_at(r, '#')
      read_char(r)
      get(r.labels, label) do
        read_error(r, "the label `#$label=` does not precede `#$label#` (circular forms are not supported)")
      end
    else
      read_error(r, "invalid syntax `#$label$(read_atom_text(r))`")
    end
  end

# Strings

# The index of the quote that ends the string whose content starts at the index, if any.
closing_quote(text, index) =
  let stop = findnext(in("\"\\"), text, index)
    # Skips the characters that follow the backslashes.
    while !isnothing(stop) && text[stop] == '\\'
      stop = stop == lastindex(text) ? nothing : findnext(in("\"\\"), text, nextind(text, stop + 1))
    end
    stop
  end

read_string(r) =
  let line = r.line,
      stop = closing_quote(r.text, r.offset)
    isnothing(stop) ?
      incomplete_error(r, "unterminated string", line) :
      let content = read_until(r, stop)
        read_char(r)
        try
          unescape(content)
        catch e
          e isa ArgumentError ? read_error(r, "$(e.msg) in a string", line) : rethrow()
        end
      end
  end

#=
The escape sequences are the ones of Julia, including the ones that remove the special
meaning of a character in Julia. A backslash at the end of a line joins it to the next one,
without the whitespace around the line break. A line break is always just a newline character.
=#
unescape(content) =
  unescape_string(replace(content, r"\\(?:[ \t]*\r?\n[ \t]*|.)"s => unescape_special, r"\r\n?" => "\n"))

unescape_special(escape) =
  occursin('\n', escape) ? "" :
  escape[2] in "\$'`" ? escape[2:2] :
  escape

# Numbers. All these functions return nothing when the text does not represent a number.

const integer_regexes = Dict(
   2 => r"\A[+-]?[01]+\z",
   8 => r"\A[+-]?[0-7]+\z",
  10 => r"\A[+-]?[0-9]+\z",
  16 => r"\A[+-]?[0-9a-fA-F]+\z")
const decimal_regex = r"\A([+-]?(?:[0-9]+(?:\.[0-9]*)?|\.[0-9]+))(?:([esfdlESFDL])([+-]?[0-9]+))?\z"

# The parameter decimal is the function that converts the numbers with a point or an exponent.
number(text; base=10, decimal=float_decimal) =
  @something(integer(text, base), fraction(text, base), base == 10 ? decimal(text) : nothing, Some(nothing))

# Just like in Julia, the type depends on the number.
integer(text, base) =
  occursin(get(integer_regexes, base, r"\A[+-]?[0-9a-zA-Z]+\z"), text) ?
    @something(tryparse(Int, text; base), tryparse(Int128, text; base), tryparse(BigInt, text; base), Some(nothing)) :
    nothing

fraction(text, base) =
  let parts = split(text, '/'),
      (n, d) = length(parts) == 2 ? map(part -> integer(part, base), parts) : (nothing, nothing)
    isnothing(n) || isnothing(d) || startswith(parts[2], r"[+-]") || iszero(n) && iszero(d) ?
      nothing :
      reduce_fraction(n//d)
  end

reduce_fraction(f) = denominator(f) == 1 ? numerator(f) : f

float_decimal(text) =
  let m = match(decimal_regex, text)
    isnothing(m) ? nothing :
    let (mantissa, marker, exponent) = m,
        T = marker in ("f", "F", "s", "S") ? Float32 : Float64,
        text = isnothing(exponent) ? mantissa : "$(mantissa)e$exponent",
        # Julia does not parse the numbers that underflow.
        value = @something(tryparse(T, text), T(parse(BigFloat, text)))
      isinf(value) ? nothing : value
    end
  end

const max_exact_exponent = 10_000 # A limit to the memory used by, e.g., #e1e1000000000

exact_decimal(text) =
  let m = match(decimal_regex, text)
    isnothing(m) ? nothing :
    let (mantissa, _, exponent) = m,
        (whole, decimals) = (split(mantissa, '.')..., ""),
        exponent = isnothing(exponent) ? 0 : tryparse(Int, exponent)
      isnothing(exponent) || abs(exponent) > max_exact_exponent ?
        nothing :
        smallest(reduce_fraction(parse(BigInt, whole * decimals) * (big(10)//1)^(exponent - length(decimals))))
    end
  end

# The same number with the types that it has when it is written without an exponent.
smallest(n::Integer) = integer(string(n), 10)
smallest(f::Rational) = smallest(numerator(f))//smallest(denominator(f))

inexact(x::Nothing) = x
inexact(x::AbstractFloat) = x
inexact(x) = Float64(x)

const radices = Dict("b" => 2, "o" => 8, "d" => 10, "x" => 16)
const prefix_regex = r"\A(?:([bodx])(?:#([ei]))?|([ei])(?:#([bodx]))?)(.+)\z"is

# The number whose text, without the first #, has a radix, an exactness or both.
prefixed_number(text) =
  let m = match(prefix_regex, text)
    isnothing(m) ? nothing :
    let base = radices[lowercase(something(m[1], m[4], "d"))],
        exactness = lowercase(something(m[2], m[3], "")),
        text = m[5]
      exactness == "e" ? number(text; base, decimal=exact_decimal) :
      exactness == "i" ? inexact(number(text; base)) :
      number(text; base)
    end
  end

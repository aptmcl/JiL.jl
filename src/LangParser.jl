#=
The convention is that an opening parenthesis at the beginning of a 
line means we have JiL code.

This means that, in order to parse Julia code that starts with an
open parenthesis, e.g., to create a tuple, one needs to preceed
the code with some whitespaces.
=#

looks_like_lisp(text) = 
  startswith(text, "(")

#=
Distinguishes hitting the end of the input (e.g., after a stray close
parenthesis was ignored, or after a trailing comment) from reading an
actual value: no form should be produced in that case.
=#
const reader_eof = gensym("reader_eof")

lisp_read(text, offset=1, filename="nofile", line=1) =
  let parser = JiLIO(input=text, offset=offset, filename=Symbol(filename), line=line)
    try
      let lisp_form = read(reader_eof, parser)
        # An atom might have read the delimiter that follows it, which still
        # needs to be processed (e.g., it might start a comment).
        (lisp_form,
         pushedCharP(parser) && parser.pushedChar != EOF_CHAR ?
           prevind(text, parser.offset) :
           parser.offset)
      end
    catch e
      if e === EOFError()
        (Expr(:incomplete, "Input error"), parser.offset)
      else
        rethrow(e)
      end
    end
  end

#=
Line number of the (1-based) offset, given the line number of the (1-based)
start, by default, the start of the text. The lineno reported by the parser
hook can be 0; treat it as 1.
=#
line_at(text, offset, lineno, start=1) =
  max(lineno, 1) + count(==('\n'), SubString(text, start, thisind(text, max(offset - 1, 0))))

#=
Offsets are measured in bytes, not in characters, so they must be compared to
ncodeunits(text) and not to length(text), which is smaller in non-ASCII text.
=#
skip_whitespace(text, index) =
  something(findnext(!isspace, text, index), ncodeunits(text) + 1)

get_parser_for(str) =
  if str == "jil"
    jil_parse
  elseif str == "julia"
    julia_parser
  else
    nothing
  end

#=
// Parse `text` starting at 0-based `offset` and attributing the content to
// `filename`. Return an svec of (parsed_expr, final_offset)
=#
lang_parse(text::Union{Core.SimpleVector,String}, filename::String, lineno, offset, options) =
  # Only entire inputs (files and the REPL) might contain JiL. The remaining
  # options, :statement and :atom, come from Meta.parse, which means Julia.
  options === :all ?
    lang_parse_all(text, filename, lineno, offset, options) :
    julia_parser(text, filename, lineno, offset, options)

lang_parse_all(text, filename, lineno, offset, options) =
  let matched = offset == 0 ? match(r"^#lang:(.+?)\r?\n(.+)$"s, text) : nothing
    isnothing(matched) ?
      julia_jil_parse(text, filename, lineno, offset, options) :
      let (lang, text) = matched,
          parser = get_parser_for(lang)
        isnothing(parser) ?
          (Expr(:incomplete, "No parser found for language '$lang'"), offset) :
          # The #lang: line was stripped, so the text starts one line down.
          parser(text, filename, max(lineno, 1) + 1, offset, options)
      end
  end

addform!(forms, form) =
  form isa Expr && form.head === :toplevel ?
    append!(forms, form.args) :
    push!(forms, form)

maybe_wrap_toplevel(forms) =
  length(forms) == 1 ?
    forms[1] :
    Expr(:toplevel, forms...)

jil_parse(text::Union{Core.SimpleVector,String}, filename::String, lineno, offset, options) =
  let forms = []
    offset = skip_whitespace(text, offset + 1)
    while offset <= ncodeunits(text)
      let (form, new_offset) = jil_parse_1(text, offset, filename, lineno)
        if form !== reader_eof
          push!(forms, LineNumberNode(line_at(text, offset, lineno), Symbol(filename)))
          addform!(forms, form)
        end
        # new_offset is the reader's next unread position (1-based),
        # which is exactly this loop's convention for offset.
        offset = skip_whitespace(text, new_offset)
      end
    end
    (Expr(:toplevel, forms...), offset)
  end

debug_lisp_to_julia = false

jil_parse_1(text, offset, filename="nofile", lineno=1) =
  let line = line_at(text, offset, lineno),
      (lisp_form, new_offset) = lisp_read(text, offset, filename, line)
    lisp_form === reader_eof || lisp_form isa Expr ?
      (lisp_form, new_offset) :
      let loc = something(sourced_loc(lisp_form), LineNumberNode(line, Symbol(filename))),
          julia_form = Expr(:macrocall, Symbol("@tojulia_toplevel_wrapper"), loc, lisp_form)
        debug_lisp_to_julia && println(" <=> ", julia_form)
        (julia_form, new_offset)
      end
  end

export @tojulia_toplevel_wrapper
macro tojulia_toplevel_wrapper(lisp_form)
  let julia_expr = tojulia_toplevel(lisp_form, __module__)
    debug_lisp_to_julia && println(" => ", julia_expr)
    esc(julia_expr)
  end
end
  

ends_incomplete(ast) =
  ast isa Expr &&
  (ast.head === :incomplete ||
   (ast.head === :toplevel && !isempty(ast.args) && ends_incomplete(ast.args[end])))

ends_in_comment(ast) =
  ends_incomplete(ast) &&
  (ast.head === :toplevel ?
     ends_in_comment(ast.args[end]) :
     Base.incomplete_tag(ast) === :comment)

is_doc(ast) =
  Meta.isexpr(ast, :macrocall) && ast.args[1] == GlobalRef(Core, Symbol("@doc"))

#=
The Julia statement that contains the 0-based position pos or that starts after
it, searching from offset. This is a loop, and not a recursive function, because
a file might have more statements than the calls that fit in the stack.
=#
statement_around(text, filename, line, offset, pos) =
  while true
    let (ast, stop) = julia_parser(text, filename, line, offset, :statement)
      offset < stop < pos || return (ast, offset, stop)
      offset = stop
    end
  end

#=
The Julia chunk that starts at the 0-based offset ends right before the next
line-initial parenthesis, so that it includes the entire line terminator, be it
LF or CRLF. However, when that leaves the last statement incomplete, the
parenthesis is part of that statement (e.g., it is inside a string, a call, or a
function body), so the search continues after it. Jumping over the statement is
not needed for correctness, but it avoids reparsing it for each of its
line-initial parentheses, which takes seconds in, e.g., a large array of tuples.
The jump is only possible when the end of the statement is certain. It is not in
comments, as the parser skips them, nor in strings that might be documentation,
because both extend to the following form, which might be a JiL one. When it is
known that jumping over a statement is not possible, no_jump is the end of that
statement, to avoid trying again for the parentheses that precede it.
=#
julia_chunk_end(text, filename, line, offset, from=offset + 1, no_jump=0) =
  let next_lisp = findnext("\n(", text, from)
    if isnothing(next_lisp)
      lastindex(text)
    else
      let pos = first(next_lisp),
          (chunk, _) = julia_parser(SubString(text, 1, pos), filename, line, offset, :all)
        if !ends_incomplete(chunk)
          pos
        elseif pos < no_jump
          julia_chunk_end(text, filename, line, offset, last(next_lisp), no_jump)
        else
          let (statement, start, stop) = statement_around(text, filename, line, offset, pos)
            if ends_incomplete(statement) || Meta.isexpr(statement, :error) || is_doc(statement)
              julia_chunk_end(text, filename, line, start, last(next_lisp), stop)
            # Julia only identifies incomplete comments at the start of the text.
            elseif stop <= pos ||
                   ends_in_comment(first(julia_parser(SubString(text, start + 1, pos), filename, line, 0, :all)))
              julia_chunk_end(text, filename, line, start, last(next_lisp))
            else
              julia_chunk_end(text, filename, line, stop, stop)
            end
          end
        end
      end
    end
  end

julia_chunk(text, filename, line, offset, options) =
  julia_parser(SubString(text, 1, julia_chunk_end(text, filename, line, offset)), filename, line, offset, options)

julia_jil_parse(text::Union{Core.SimpleVector,String}, filename::String, lineno, offset, options) =
  let forms = [],
      start = offset + 1 # lineno is the number of the line that contains it
    offset = skip_whitespace(text, start) - 1
    while offset < ncodeunits(text)
      if looks_like_lisp(SubString(text, offset + 1))
        let (ast, new_offset) = jil_parse_1(text, offset + 1, filename, lineno)
          if ast isa Expr && ast.head === :incomplete
            return (ast, new_offset)
          else
            if ast !== reader_eof
              push!(forms, LineNumberNode(line_at(text, offset + 1, lineno), Symbol(filename)))
              addform!(forms, ast)
            end
            # new_offset is the reader's next unread position (1-based);
            # this loop's offset is a 0-based boundary, hence the -1.
            offset = skip_whitespace(text, new_offset) - 1
          end
        end
      else
        # The Julia parser expects the number of the line where the chunk starts.
        let line = line_at(text, offset + 1, lineno, start),
            (ast, new_offset) = julia_chunk(text, filename, line, offset, options)
          if ast isa Expr && ast.head === :toplevel
            # new_offset is already a 0-based boundary, just like offset.
            (append!(forms, ast.args); offset = new_offset)
          else
            return (ast, new_offset)
          end
        end
      end
    end
    (Expr(:toplevel, forms...), offset)
  end

lang_parse(text::AbstractString, filename::AbstractString, lineno, offset, options) =
  lang_parse(String(text), String(filename), lineno, offset, options)

jil_parse(text::AbstractString, filename::AbstractString, lineno, offset, options) =
  jil_parse(String(text), String(filename), lineno, offset, options)

julia_jil_parse(text::AbstractString, filename::AbstractString, lineno, offset, options) =
  julia_jil_parse(String(text), String(filename), lineno, offset, options)

# To save/restore the Julia parser
const julia_parser = getglobal(Core, :_parse)

install_jil_parser() = begin
    # Julia calls the parser in the world where Julia started (e.g., to load a
    # package from source), where the methods of lang_parse do not exist yet.
    Core._setparser!(Base.Fix1(Base.invokelatest, lang_parse))
    :jil
end

restore_julia_parser() = begin
    Core._setparser!(julia_parser)
    :julia
end
#restore_julia_parser()

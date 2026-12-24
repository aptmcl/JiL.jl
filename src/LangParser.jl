#=
The convention is that an opening parenthesis at the beginning of a 
line means we have JiL code.

This means that, in order to parse Julia code that starts with an
open parenthesis, e.g., to create a tuple, one needs to preceed
the code with some whitespaces.
=#

# Matching a regex takes time proportional to the text, hence the small one.
looks_like_lisp(text) = 
  startswith(first(text, 3), r"\(|'\((?!')|`\(")

#=
The same applies to quoted lists. This does not conflict with Julia, where '(' is
a character (so '('a b) is not a quoted list) and commands cannot have parentheses.

JiL comments are also recognized at the beginning of a line and after a JiL form.
However, as #| might also start a Julia comment (e.g., #| echo: false), it only
starts a JiL one if there is a matching |#.
=#
const jil_start_regex = r"\n(?=\(|'\((?!')|`\(|;|#\|)"

# The index after the JiL comment that starts at the index, if there is one.
comment_end(text, index) =
  let rest = SubString(text, index)
    startswith(rest, ';') ? something(findnext('\n', text, index), ncodeunits(text)) + 1 :
    # Looking for |# first avoids counting the nested comments for each one that has no end.
    startswith(rest, "#|") && occursin("|#", rest) ? block_comment_end(text, index + 2) :
    nothing
  end

# The index of the end of the line that precedes the next JiL form or comment, if any.
line_before_jil(text, index) =
  let next = findnext(jil_start_regex, text, index)
    # This is a loop because of the stack that many Julia comments would need.
    while !isnothing(next) &&
          startswith(SubString(text, first(next) + 1), '#') &&
          isnothing(comment_end(text, first(next) + 1))
      next = findnext(jil_start_regex, text, first(next) + 1)
    end
    isnothing(next) ? nothing : first(next)
  end

#=
A syntax error, as Julia expects it: it can only be at the end of a :toplevel, after its
location. An error that might be solved with more text has the message in a string.
=#
error_form(e::ReadError) =
  Expr(:toplevel, e.loc,
       Expr(e.head, e.head === :incomplete ? e.msg : Meta.ParseError(sprint(showerror, e), e)))

ends_in(heads, ast) =
  Meta.isexpr(ast, heads) ||
  Meta.isexpr(ast, :toplevel) && !isempty(ast.args) && ends_in(heads, ast.args[end])

ends_in_error(ast) = ends_in((:error, :incomplete), ast)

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
    native_parser
  else
    nothing
  end

# The parser that Julia was using when JiL was compiled.
const original_parser = getglobal(Core, :_parse)

#=
Since version 1.14, Julia gives one more argument to the parser, the edition of the syntax,
and the result is a Syntax. In the previous versions, there are no more arguments and the
result is an Expr. The JiL parser only deals with Expr, so the conversions are done when
calling the parser of Julia (see julia_parser) and when returning to Julia (see lang_parse).
=#
const syntax_edition =
  ScopedValue{Tuple}(isdefined(Base, :OLDEST_EDITION) ? (Base.OLDEST_EDITION,) : ())

native_parser(text, filename, lineno, offset, options) =
  original_parser(text, filename, lineno, offset, options, syntax_edition[]...)

julia_parser(text, filename, lineno, offset, options) =
  let (ast, stop) = native_parser(text, filename, lineno, offset, options)
    (as_expr(ast), stop)
  end

as_expr(ast) = ast
as_syntax(ast, loc) = ast
if isdefined(Base, :Syntax)
  as_expr(ast::Base.Syntax) = Base.syntax_to_expr(ast)
  as_syntax(ast::Expr, loc) =
    Base.expr_to_syntax(ast, loc, Base.SyntaxContext(nothing, nothing, only(syntax_edition[]), false))
end

#=
// Parse `text` starting at 0-based `offset` and attributing the content to
// `filename`. Return an svec of (parsed_expr, final_offset)
=#
lang_parse(text::String, filename::String, lineno, offset, options) =
  # Only entire inputs (files and the REPL) might contain JiL. The remaining
  # options, :statement and :atom, come from Meta.parse, which means Julia.
  # However, the REPL uses :statement to split the text that is pasted, so the code
  # that is inside #| and |# cannot be mistaken for a statement.
  options === :all ? lang_parse_all(text, filename, lineno, offset, options) :
  options === :statement ? parse_statement(text, filename, lineno, offset) :
  native_parser(text, filename, lineno, offset, options)

# Julia knows more about its own code than what is in an Expr, e.g., the columns.
lang_parse(text::String, filename::String, lineno, offset, options, edition) =
  ScopedValues.with(syntax_edition => (edition,)) do
    let (ast, stop) = options === :all && is_julia(text, filename, lineno, offset) ?
                        native_parser(text, filename, lineno, offset, options) :
                        lang_parse(text, filename, lineno, offset, options)
      (as_syntax(ast, LineNumberNode(max(lineno, 1), Symbol(filename))), stop)
    end
  end

# In C (e.g., in jl_eval_string), the text is a pointer and a length, and so is the result.
lang_parse(text::Core.SimpleVector, filename::String, args...) =
  Core.svec(lang_parse(unsafe_string(text...), filename, args...)...)

parse_statement(text, filename, lineno, offset) =
  let start = skip_block_comments(text, offset + 1)
    native_parser(text, filename, lineno + newlines(text, offset + 1, start), start - 1, :statement)
  end

# The index after the last JiL block comment that precedes the statement that starts
# at the index, or the same index if there is none.
skip_block_comments(text, index) =
  let next = index
    while true
      let start = skip_whitespace(text, next),
          rest = SubString(text, start),
          line_initial = start == next || text[prevind(text, start)] == '\n',
          jil_stop = line_initial && startswith(rest, "#|") ? comment_end(text, start) : nothing,
          stop = !isnothing(jil_stop) ? jil_stop :
                 startswith(rest, "#=") ? block_comment_end(text, start + 2, r"=#|#=") :
                 startswith(rest, '#') ? findnext('\n', text, start) :
                 nothing
        isnothing(stop) && return index
        isnothing(jil_stop) || (index = jil_stop)
        next = stop
      end
    end
  end

# The line that identifies the language of a file, if there is one.
lang_line(text, offset) =
  offset == 0 ? match(r"^\ufeff?#lang:([^\n]*)\n", text) : nothing

# Just like Julia, ignore the byte order mark that some editors write.
skip_byte_order_mark(text, offset) =
  offset == 0 && startswith(text, '\ufeff') ? ncodeunits('\ufeff') : offset

lang_parse_all(text, filename, lineno, offset, options) =
  let line = lang_line(text, offset)
    isnothing(line) ?
      julia_jil_parse(text, filename, lineno, skip_byte_order_mark(text, offset), options) :
      let lang = strip(only(line)),
          parser = get_parser_for(lang)
        isnothing(parser) ?
          (error_form(ReadError(:error, "there is no parser for the language `$lang`",
                                LineNumberNode(max(lineno, 1), Symbol(filename)))),
           ncodeunits(text)) :
          parser(text, filename, max(lineno, 1) + 1, ncodeunits(line.match), options)
      end
  end

# Is there only Julia code after the 0-based offset?
is_julia(text, filename, lineno, offset) =
  let start = skip_whitespace(text, skip_byte_order_mark(text, offset) + 1)
    isnothing(lang_line(text, offset)) &&
    (start > ncodeunits(text) ||
     !looks_like_lisp(SubString(text, start)) &&
     isnothing(comment_end(text, start)) &&
     julia_chunk_end(text, filename, max(lineno, 1), start - 1) == lastindex(text))
  end

addform!(forms, form) =
  Meta.isexpr(form, :toplevel) ?
    append!(forms, form.args) :
    push!(forms, form)

only_comments(ast) =
  Meta.isexpr(ast, :toplevel) && all(arg -> arg isa LineNumberNode, ast.args)

maybe_wrap_toplevel(forms) =
  length(forms) == 1 ?
    forms[1] :
    Expr(:toplevel, forms...)

jil_parse(text::String, filename::String, lineno, offset, options) =
  let forms = [],
      start = offset + 1, # lineno is the number of the line that contains it
      offset = skip_whitespace(text, start),
      line = max(lineno, 1) + newlines(text, start, offset)
    while offset <= ncodeunits(text)
      let (form, new_offset) = jil_parse_1(text, offset, filename, line),
          # new_offset is the reader's next unread position (1-based),
          # which is exactly this loop's convention for offset.
          next = skip_whitespace(text, new_offset)
        if form !== reader_eof
          push!(forms, LineNumberNode(line, Symbol(filename)))
          addform!(forms, form)
        end
        ends_in_error(form) && break
        line += newlines(text, offset, next)
        offset = next
      end
    end
    (Expr(:toplevel, forms...), offset)
  end

# With a GlobalRef, the macro does not need to be visible where the forms are.
const wrapper_ref = GlobalRef(@__MODULE__, Symbol("@tojulia_toplevel_wrapper"))

# The line is the one of the offset. After an error, there is nothing else to parse.
jil_parse_1(text, offset, filename="nofile", line=1) =
  try
    let (lisp_form, new_offset) = lisp_read(text, offset, filename, line)
      lisp_form === reader_eof ?
        (lisp_form, new_offset) :
        let loc = something(sourced_loc(lisp_form), LineNumberNode(line, Symbol(filename))),
            julia_form = Expr(:macrocall, wrapper_ref, loc, lisp_form)
          debug_lisp_to_julia[] && println(" <=> ", julia_form)
          (julia_form, new_offset)
        end
    end
  catch e
    e isa ReadError ? (error_form(e), ncodeunits(text) + 1) : rethrow()
  end

macro tojulia_toplevel_wrapper(lisp_form)
  let julia_expr = tojulia_toplevel(lisp_form, __module__)
    esc(debug_lisp_to_julia[] ? shown_expansion(julia_expr, __module__) : julia_expr)
  end
end

# The macros must not be expanded again, because they might have side effects.
shown_expansion(julia_expr, mod) =
  let expansion = macroexpand(mod, julia_expr)
    println(" => ", clean_expr(expansion))
    expansion
  end
  

ends_incomplete(ast) = ends_in((:incomplete,), ast)

ends_in_comment(ast) =
  ends_incomplete(ast) &&
  (ast.head === :toplevel ?
     ends_in_comment(ast.args[end]) :
     Base.incomplete_tag(ast) === :comment)

# The index after the block comment of Julia that contains pos, if there are only comments
# and whitespace between the index and that comment.
julia_comment_end(text, index, pos) =
  while true
    let start = skip_whitespace(text, index),
        rest = SubString(text, start),
        stop = start > pos ? nothing :
               startswith(rest, "#=") ? block_comment_end(text, start + 2, r"=#|#=") :
               startswith(rest, '#') ? findnext('\n', text, start) :
               nothing
      (isnothing(stop) || stop > pos) && return stop
      index = stop
    end
  end

# Statements separated by semicolons are in a :toplevel.
is_doc(ast) =
  Meta.isexpr(ast, :toplevel) ?
    any(is_doc, ast.args) :
    Meta.isexpr(ast, :macrocall) && ast.args[1] == GlobalRef(Core, Symbol("@doc"))

# Is there a syntax error in the statement that starts at or before the 0-based position?
is_error_before(ast, pos) =
  Meta.isexpr(ast, :error) &&
  let e = ast.args[1]
    !(e isa Meta.ParseError && e.detail isa Base.JuliaSyntax.ParseError) ||
    any(d -> Base.JuliaSyntax.first_byte(d) <= pos, e.detail.diagnostics)
  end

# Might the text before pos end in a string that documents what follows it? There might
# be comments between them. This only looks at the line that ends at pos.
might_end_in_doc(text, pos) =
  let start = something(findprev('\n', text, prevind(text, pos)), 0) + 1
    occursin(r"\"\s*(#.*)?$|=#", SubString(text, start, prevind(text, pos)))
  end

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

# The end of the line that precedes the next JiL text, ignoring the ones before no_jump,
# where the statement is still open unless it is a string. This is a loop because there
# might be many.
next_possible_end(text, from, no_jump) =
  while true
    let pos = line_before_jil(text, from)
      (isnothing(pos) || pos >= no_jump || might_end_in_doc(text, pos)) && return pos
      from = pos + 1
    end
  end

#=
The Julia chunk that starts at the 0-based offset ends right before the next
line-initial parenthesis (or anything else that starts JiL text), so that it
includes the entire line terminator, be it LF or CRLF. However, when that leaves
the last statement incomplete, the parenthesis is part of that statement (e.g.,
it is inside a string, a call, or a function body), so the search continues after
it. The same happens when it causes an error that the rest of the text solves, as
Julia 1.12 does not consider, e.g., function f(x to be incomplete. Jumping over
the statement is not needed for correctness, but it avoids reparsing it for each of its
line-initial parentheses, which takes seconds in, e.g., a large array of tuples.
The jump is only possible when the end of the statement is certain. It is not in
comments, as the parser skips them, nor in strings that might be documentation,
because both extend to the following form, which might be a JiL one. When it is
known that jumping over a statement is not possible, no_jump is the end of that
statement, to avoid trying again for the parentheses that precede it.
=#
julia_chunk_end(text, filename, line, offset, from=offset + 1, no_jump=0) =
  let pos = next_possible_end(text, from, no_jump)
    if isnothing(pos)
      lastindex(text)
    elseif !isnothing(julia_comment_end(text, offset + 1, pos))
      julia_chunk_end(text, filename, line, offset, julia_comment_end(text, offset + 1, pos), no_jump)
    else
      let (chunk, _) = julia_parser(SubString(text, 1, pos), filename, line, offset, :all)
        if !ends_in_error(chunk)
          pos
        elseif pos < no_jump
          julia_chunk_end(text, filename, line, offset, pos + 1, no_jump)
        else
          let (statement, start, stop) = statement_around(text, filename, line, offset, pos)
            if !ends_incomplete(chunk) && (is_error_before(statement, pos) || stop <= pos)
              pos
            elseif !isnothing(julia_comment_end(text, start + 1, pos))
              julia_chunk_end(text, filename, line, start, pos)
            elseif ends_incomplete(statement) || Meta.isexpr(statement, :error) || is_doc(statement)
              julia_chunk_end(text, filename, line, start, pos + 1, stop)
            # Julia only identifies incomplete comments at the start of the text.
            elseif stop <= pos ||
                   ends_in_comment(first(julia_parser(SubString(text, start + 1, pos), filename, line, 0, :all)))
              julia_chunk_end(text, filename, line, start, pos + 1)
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

julia_jil_parse(text::String, filename::String, lineno, offset, options) =
  let forms = [],
      start = offset + 1, # lineno is the number of the line that contains it
      offset = skip_whitespace(text, start) - 1,
      line = max(lineno, 1) + newlines(text, start, offset + 1)
    while offset < ncodeunits(text)
      let comment_stop = comment_end(text, offset + 1),
          # The new offset is a 0-based boundary, just like offset.
          (ast, new_offset) =
            if !isnothing(comment_stop)
              (reader_eof, comment_stop - 1)
            elseif looks_like_lisp(SubString(text, offset + 1))
              # The reader's next unread position is 1-based, hence the -1.
              let (ast, next) = jil_parse_1(text, offset + 1, filename, line)
                (ast, next - 1)
              end
            else
              julia_chunk(text, filename, line, offset, options)
            end,
          next = skip_whitespace(text, new_offset + 1) - 1
        # The comments that follow a form must not replace its value.
        if ast !== reader_eof && !(only_comments(ast) && !isempty(forms))
          Meta.isexpr(ast, :toplevel) || push!(forms, LineNumberNode(line, Symbol(filename)))
          addform!(forms, ast)
        end
        ends_in_error(ast) && return (Expr(:toplevel, forms...), new_offset)
        line += newlines(text, offset + 1, next + 1)
        offset = next
      end
    end
    (Expr(:toplevel, forms...), offset)
  end

lang_parse(text::AbstractString, filename::AbstractString, lineno, offset, options) =
  lang_parse(String(text), String(filename), lineno, offset, options)
lang_parse(text::AbstractString, filename::AbstractString, lineno, offset, options, edition) =
  lang_parse(String(text), String(filename), lineno, offset, options, edition)

jil_parse(text::AbstractString, filename::AbstractString, lineno, offset, options) =
  jil_parse(String(text), String(filename), lineno, offset, options)

julia_jil_parse(text::AbstractString, filename::AbstractString, lineno, offset, options) =
  julia_jil_parse(String(text), String(filename), lineno, offset, options)

"""
    install_jil_parser()

Make Julia accept JiL forms in files, strings and in the REPL.

This is automatic when JiL is loaded. See [`restore_julia_parser`](@ref).
"""
install_jil_parser() = begin
    # Julia calls the parser in the world where Julia started (e.g., to load a
    # package from source), where the methods of lang_parse do not exist yet.
    Core._setparser!(Base.Fix1(Base.invokelatest, lang_parse))
    :jil
end

"""
    restore_julia_parser()

Make Julia use its own parser again, which does not accept JiL forms.
"""
restore_julia_parser() = begin
    Core._setparser!(original_parser)
    :julia
end

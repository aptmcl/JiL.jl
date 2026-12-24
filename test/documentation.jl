include("helpers.jl")
using REPL: REPL # It is what shows the documentation

@testset "Docstrings" begin
  @test Base.Docs.undocumented_names(JiL) == []
end

#=
The examples of the README are evaluated in order, as in a single session of the REPL. They are
the blocks of code in the languages scheme, jl and julia. Each block is either the content of a
file or a sequence of inputs, after the prompt, followed by what the REPL shows.
=#
module Session
using JiL
end

struct Example
  line::Int
  input::String
  expected::Union{Nothing,String}
end

const readme = replace(read(joinpath(@__DIR__, "..", "README.md"), String), "\r\n" => "\n")

const prompt = "julia> "

examples(text) =
  [example
   for block in eachmatch(r"^```(?:scheme|jl|julia)\n(.*?)^```$"ms, text)
   for example in block_examples(block[1], count('\n', text[1:block.offset]) + 2)]

block_examples(code, line) =
  startswith(code, prompt) ?
    [interaction(m[1], line + count('\n', code[1:m.offset])) for m in eachmatch(r"^julia> (.*?)(?=^julia> |\z)"ms, code)] :
    [Example(line, code, nothing)]

# The lines of the input, after the first one, are aligned with it.
interaction(text, line) =
  let lines = split(text, '\n'),
      indent = " "^length(prompt),
      n = something(findfirst(!startswith(indent), lines[2:end]), length(lines))
    Example(line,
            join([lines[1]; chopprefix.(lines[2:n], indent)], '\n'),
            strip(join(lines[n+1:end], '\n'), '\n'))
  end

# What the REPL shows, except the stack traces.
shown(input) =
  strip(output_of() do
          try
            show_value(include_string(Session, input, "README.md"))
          catch e
            print("ERROR: ")
            Base.invokelatest(showerror, IOContext(stdout, :module => Session), e isa LoadError ? e.error : e)
          end
        end, '\n')

show_value(::Nothing) = nothing
show_value(value) =
  Base.invokelatest(show, IOContext(stdout, :limit => true, :module => Session), MIME("text/plain"), value)

# What depends on the session or on the computer
normalized(text) =
  replace(text, "$Session." => "Main.", r"^ *[0-9.]+ seconds \(.*\)$"m => " (time)", r" +$"m => "")

# The part of the result to compare. When the expected result ends in ... it is just the beginning.
comparable(result, expected) =
  endswith(expected, "\n...") ?
    first(result, length(expected) - length("...")) * "..." :
    result

@testset "Examples of the README" begin
  @testset "line $(example.line)" for example in examples(readme)
    if occursin("Pkg.add", example.input)
      # Installing packages is not for tests
    elseif isnothing(example.expected)
      @test error_of(() -> include_string(Session, example.input, "README.md")) === nothing
    else
      @test comparable(normalized(shown(example.input)), normalized(example.expected)) == normalized(example.expected)
    end
  end
end

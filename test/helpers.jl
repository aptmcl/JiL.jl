# Included by each test file, as each one has its own module (see runtests.jl).
using JiL
using Test

const Here = @__MODULE__

# Evaluates JiL text just like a file that starts with #lang:jil
eval_jil(text, mod=Here) = include_string(mod, "#lang:jil\n" * text, "none")

# The exception thrown by the function, if any
error_of(f) = try f(); nothing catch e; e isa LoadError ? e.error : e end

# What the function prints
output_of(f) =
  mktemp() do path, io
    redirect_stdout(f, io)
    close(io)
    read(path, String)
  end

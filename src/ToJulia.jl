#=
The JiL 'compiler' operates during the parsing phase, injecting top-level macros 
and the corresponding macrocalls in the Julia code stream, which is then compiled 
and loaded as regular Julia code.

However, for the JiL compiler to operate properly, it needs to remember some of
the information that it collected during previous parse/compilation phases so that
it can properly process subsequent macrocalls, even in different modules that
use/import the one where the macros are defined.

This means that we need the compile-time environment to survive that compilation
phase so that it is available in subsequent compilations. The good news is that
we only need to be concerned with the global environment, as local macros are
processed locally and can then be forgotten.

One way to achieve this is to inject in Julia's code stream additional instructions
to restore the environment, possibly, overriding the one that was generated during a
previous compilation.

One additional problem is that we should take proper care of modules, which we
are not yet considering.
=#

abstract type Scope end

struct ModuleScope <: Scope
  mod::Module
  defs::Dict{Symbol, Any}
  # Julia macros can only be defined at the top level.
  # This means that local macros must be lifted.
  lifted_forms::Vector{Expr}
end

new_module_scope(mod) =
  ModuleScope(mod, Dict{Symbol, Any}(), Expr[])

const JiL_scope = new_module_scope(@__MODULE__)

print_scope_defs(io, defs) = begin
  for (k, v) in defs
      println(io, "  [$k => $(typeof(v))]")
    end
end

Base.show(io::IO, scope::ModuleScope) =
  begin
    println(io, "Scope:", nameof(scope.mod))
    #print_scope_defs(io, scope.defs)
  end

struct LocalScope <: Scope
  parent::Scope
  defs::Dict{Symbol, Any}
end

Base.show(io::IO, scope::LocalScope) =
  begin
    show(io, scope.parent)
    println(io, "  ------")
    print_scope_defs(io, scope.defs)
  end

new_local_scope(names, inits, parent) =
  let frobnicate(names, inits, newnames, newinits) =
        isempty(names) ?
          (newnames, newinits) :
          let name = names[1]
            name isa Expr && name.head == :tuple ?
              frobnicate([name.args..., names[2:end]...], [[:(init[$i]) for i in 1:length(name.args)]..., inits[2:end]], newnames, newinits) :
              frobnicate(names[2:end], inits[2:end], [names[1], newnames...], [inits[1], newinits...])
          end
    LocalScope(parent, Dict{Symbol, Any}(map(=>, frobnicate(names, inits, [], [])...)))
  end

top_scope(s::ModuleScope) = s
top_scope(s::LocalScope) = top_scope(s.parent)

#=
The scope of code that is not at toplevel but whose definitions go to the module:
the form of a global in a local scope and the body of a try at toplevel.
=#
struct GlobalScope{S<:Scope} <: Scope
  parent::S
end

Base.show(io::IO, s::GlobalScope) = show(io, s.parent)

top_scope(s::GlobalScope) = top_scope(s.parent)

# In (global (def v init)), only v is global, not the definitions in init.
value_scope(s::Scope) = s
value_scope(s::GlobalScope{LocalScope}) = s.parent

global_form_scope(s::Scope) = s
global_form_scope(s::LocalScope) = GlobalScope(s)

try_body_scope(s::Scope) = s
try_body_scope(s::ModuleScope) = GlobalScope(s)

lift!(form, scope) = 
  let scope = top_scope(scope)
    #println("Injecting $form in $scope")
    push!(scope.lifted_forms, form)
  end

# Bindings

add_binding!(name, init, scope) =
  scope.defs[name] = init

get_binding(name, scope::ModuleScope) =
  get(scope.defs, name) do
    find_macro(name, scope.mod)
  end

#=
Macros are found through the bindings of the module, just like Julia does with its
own. Thus, it does not matter how the module got them (e.g., with using or import,
in JiL or in Julia). The macros of JiL are a special case: they are available in all
JiL code, unless the module defines or explicitly imports something with that name.
=#
find_macro(name, mod) =
  let jil_macro = macro_or_nothing(get(JiL_scope.defs, name, nothing)),
      value = global_value(mod, name),
      module_macro = macro_from_value(value)
    !isnothing(module_macro) ? module_macro :
    isnothing(jil_macro) || declares(mod, name) ? nothing :
    jil_macro
  end

# In the latest world, because the module might have changed during the expansion.
global_value(mod, name) =
  Base.invokelatest(isdefined, mod, name) ?
    Base.invokelatest(getglobal, mod, name) :
    nothing

# Whether the module defines or explicitly imports the name, instead of just getting
# it from the exports of a module that it uses.
declares(mod, name) =
  !Base.is_some_implicit(Base.invokelatest(Base.binding_kind, mod, name))

# The name of a JiL macro is bound to the function of the corresponding Julia macro,
# which was defined in the module that has the scope where the JiL macro is registered.
macro_from_value(value) = nothing
macro_from_value(f::Function) =
  startswith(String(nameof(f)), "@") ?
    let scope = find_JiL_scope(parentmodule(f)),
        is_macro_of_f(def) = !isnothing(macro_or_nothing(def)) && def.name === nameof(f)
      isnothing(scope) ?
        nothing :
        let name = findfirst(is_macro_of_f, scope.defs)
          isnothing(name) ? nothing : scope.defs[name]
        end
    end :
    nothing

get_binding(name, scope::LocalScope) =
  get(scope.defs, name) do
    get_binding(name, scope.parent)
  end

islocal(name, scope::ModuleScope) =
  haskey(scope.defs, name) ? false : error("Unbound variable $name")

islocal(name, scope::LocalScope) =
  haskey(scope.defs, name) ? true : islocal(name, scope.parent)

add_binding!(name, init, scope::GlobalScope) =
  add_binding!(name, init, top_scope(scope))
get_binding(name, scope::GlobalScope) = get_binding(name, scope.parent)
islocal(name, scope::GlobalScope) = islocal(name, scope.parent)

# For tuple assignment
islocal(names::Expr, scope::LocalScope) = all(v -> islocal(v, scope), names.args)

#=
Defined functions and macros need to be registered so that we know
what to do when they are called.
=#
# Functions
struct JiLFunction
  scope
  parameters
  body
end

Base.show(io::IO, f::JiLFunction) =
  begin
    println(io, "(lambda $(f.parameters) -> $(f.body))")
  end

# Macros
# For now, nothing fancy, no phases, no hygiene, just CL-like macros
struct JiLMacro
  name
  scope
  parameters
  body
end

Base.show(io::IO, m::JiLMacro) =
  begin
    println(io, "(macro $(m.name) $(m.parameters) $(m.body))")
  end

# For now, nothing fancy, no phases, no hygiene, just CL-like symbol macros
struct JiLSymbolMacro
  name
  scope
  body
end

macro_or_nothing(def) = nothing
macro_or_nothing(def::Union{JiLMacro, JiLSymbolMacro}) = def

Base.show(io::IO, m::JiLSymbolMacro) =
  begin
    println(io, "(symbol-macro $(m.name) $(m.body))")
  end
######################################################
# The fundamental operation is the conversion to Julia
tojulia(form::Any, scope) = error("Unknown form '$(form)' of type $(typeof(form))")

# Currying
tojulia(scope::Scope) = form -> tojulia(form, scope)

#=
Source locations. The reader wraps each compound form in a Sourced carrying
a LineNumberNode (see Sourced.jl). While lowering, current_loc tracks the
location of the innermost enclosing form that has one; it provides the
location for generated macrocalls and for forms that have none of their
own, e.g., forms freshly built by macros, which are attributed to the
macro call site.
=#
const current_loc = Ref{LineNumberNode}(LineNumberNode(0, :JiL))

with_loc(f, loc::LineNumberNode) =
  let saved = current_loc[]
    current_loc[] = loc
    try
      f()
    finally
      current_loc[] = saved
    end
  end
with_loc(f, loc::Nothing) = f()

loc_or_current(form) = something(sourced_loc(form), current_loc[])

#=
current_def tracks the name of the innermost definition being lowered, so
that anonymous functions can be named after their context: a lambda inside
(def (sign x) ...) at line 23 becomes sign/lambda:23 in stack frames.
=#
const current_def = Ref{Union{Symbol, Nothing}}(nothing)

with_def(f, name::Symbol) =
  let saved = current_def[]
    current_def[] = name
    try
      f()
    finally
      current_def[] = saved
    end
  end

lambda_name() =
  Symbol(isnothing(current_def[]) ? "" : string(current_def[], "/"),
         "lambda:", current_loc[].line)

tojulia(form::Sourced, scope) =
  with_loc(() -> tojulia(unsourced(form), scope), sourced_loc(form))

tojulia(op::Sourced, args, scope) = # compound form in operator position
  tojulia(unsourced(op), args, scope)

tojulia_var(form::Sourced, scope) = tojulia_var(unsourced(form), scope)

# A sequence of statements, each preceded by its source location when known.
tojulia_body(forms, scope) =
  let res = Any[]
    for form in forms
      let l = sourced_loc(form)
        isnothing(l) || push!(res, l)
        push!(res, tojulia(form, scope))
      end
    end
    res
  end

# Top-level forms need to be treated specially, as they need to include 
# all lifted forms during the conversion (mainly local macros that need to be at toplevel).
tojulia_toplevel(form, scope::Scope) =
  let ast = tojulia(form, scope)
    maybe_wrap_toplevel([take_lifted!(scope)..., ast])
  end

tojulia_toplevel(form, mod::Module) =
  tojulia_toplevel(form, find_or_create_JiL_scope(mod))

take_lifted!(scope) =
  let lifted_forms = top_scope(scope).lifted_forms,
      forms = copy(lifted_forms)
    empty!(lifted_forms)
    forms
  end

#=
The result of a macro call in a local scope is not at toplevel, so it cannot
include the definitions of the local macros that were lifted. As these are only
needed for the remaining macro expansion, they are immediately defined and the
expansion is finished in the latest world, the first one where they exist.
=#
tojulia_expansion(form, scope::ModuleScope, mod) =
  tojulia_toplevel(form, scope)

tojulia_expansion(form, scope::Scope, mod) =
  let ast = tojulia(form, scope),
      macro_defs = take_lifted!(scope)
    foreach(macro_def -> Core.eval(mod, macro_def), macro_defs)
    isempty(macro_defs) ? ast : Base.invokelatest(macroexpand, mod, ast)
  end

# Syntax checking

syntax_error(msg) =
  error("$msg, at $(current_loc[].file):$(current_loc[].line)")

checked_args(op, args, n) =
  length(args) == n ?
    args :
    syntax_error("$op requires $n arguments but got $(length(args))")

# The single form that is equivalent to a non-empty sequence of forms
body_form(op, forms) =
  let forms = collect(forms)
    isempty(forms) ?
      syntax_error("$op requires a body") :
      length(forms) == 1 ?
        forms[1] :
        list(:begin, forms...)
  end


# If we don't know the module, we assume that it is the JiL_scope
#tojulia_toplevel(form) =
#  tojulia_toplevel(form, JiL_scope)


# Self-evaluating forms
tojulia(form::Number, scope) = form

tojulia(form::Char, scope) = form

tojulia(form::AbstractString, scope) = form

tojulia(form::Nil, scope) = form

tojulia(form::Array, scope) = form

export Keyword
struct Keyword
  sym::Symbol
end

Base.show(io::IO, k::Keyword) = print(io, "#:", k.sym)

tojulia(form::Keyword, scope) = form
#= 
Due to the presence of symbol macros, We need to distinguish a symbol being assigned 
from a symbol being evaluated. Only in latter should we attempt to expand symbol macros. 
We are not considering the CL exception of generalized assignment of symbol macros.
=#

#=
Due to the fact that dots are a legitimate character in Scheme, 
we should not do this:
tojulia_var(form::Symbol, scope) =
  let token = String(form)
    '.' in token ?
      let (pkg, name) = split(token, '.')
        Expr(:., Symbol(pkg), QuoteNode(Symbol(name)))
      end :
      form
  end
=#

tojulia_var(form::Symbol, scope) =
  form === :_ ?
    :_x :
    form

#=
We also want to allow tuples to be used in let forms, as in let-values
=#
tojulia_var(form::Cons{Symbol}, scope) =
  Expr(:tuple, [tojulia_var(v, scope) for v in form]...)

tojulia(form::Symbol, scope) =
  tojulia_var_bound_to(form, get_binding(form, scope), scope)

tojulia_var_bound_to(form, init::JiLSymbolMacro, scope) =
  tojil_macrocall(init, (), scope)

# The names shared with Base need to be translated, unless they are local variables or
# the module has its own definition, which might even be, e.g., (def round (. Base round)).
tojulia_var_bound_to(form, init::Any, scope) =
  let var = tojulia_var(form, scope)
    form in names_shared_with_base &&
    !is_local_variable(form, scope) &&
    !owns_binding(top_scope(scope).mod, form) ?
      Expr(:call, jil_version_ref, var) :
      var
  end

const jil_version_ref = GlobalRef(@__MODULE__, :jil_version)

is_local_variable(name, scope::LocalScope) =
  haskey(scope.defs, name) || is_local_variable(name, scope.parent)
is_local_variable(name, scope) = false

owns_binding(mod, name) =
  Base.invokelatest(isdefined, mod, name) &&
  Base.invokelatest(Base.binding_module, mod, name) === mod

# The names in an argument of a Julia macro, which might have been translated. The ones
# inside calls remain translated because they are meant to be evaluated.
plain_name(name) = name
plain_name(form::Expr) =
  form.head === :call && form.args[1] == jil_version_ref ? form.args[2] :
  form.head in (:block, :tuple, :vect) ? Expr(form.head, map(plain_name, form.args)...) :
  form

# Cons means that we have a combination (either a special form, or a macro or function call)
tojulia(form::Cons, scope) =
  tojulia(form.head, form.tail, scope)

tojulia(op::Cons, args, scope) = # higher-order code
  tojulia_functioncall(op, args, scope)

tojulia(op::Symbol, args, scope) =
  String(op)[1] == '@' ? #julia macro
    tojulia_macrocall(op, args, scope) :
    tojulia(Val{op}(), args, scope) # To dispatch on the operator

# Special forms are going to be detected, e.g., through type Val{:if}
# Everything else is treated here as a function/macro call.
tojulia(::Val{op}, args, scope) where {op} =
  to_julia_op_bound_to(op, get_binding(op, scope), args, scope)

to_julia_op_bound_to(op, init::JiLMacro, args, scope) =
  tojil_macrocall(init, args, scope)

to_julia_op_bound_to(op, init::Any, args, scope) =
  tojulia_functioncall(op, args, scope)

tojulia_macrocall(op, args, scope) =
  Expr(:macrocall, tojulia(op, scope), current_loc[],
       # An isolated name might not be a variable, e.g., in (@isdefined floor)
       map(plain_name, tojulia_vector(args, scope))...)

tojulia_functioncall(op, args, scope) =
  Expr(:call, tojulia(op, scope), tojulia_vector(args, scope)...)



tojulia(::Val{:(.)}, (inst, field), scope) =
  Expr(:(.), tojulia(inst, scope), QuoteNode(field))

tojulia(::Val{:(...)}, (name,), scope) =
  Expr(:(...), tojulia(name, scope))

tojulia(::Val{:kw}, (name, init), scope) =
  Expr(:kw, tojulia_var(name, scope), tojulia(init, scope))

tojulia_vector(val, scope) =
  [tojulia(e, scope) for e in val]

tojulia_tuple(val, scope) =
  tuple(tojulia_vector(val, scope)...)

# Quoted forms become runtime data, so they must not carry source locations.
tojulia(::Val{:quote}, (expr,), scope) =
  QuoteNode(strip_sourced(expr))

tojulia(::Val{:quasiquote}, (expr, ), scope) =
  tojulia(expand_quasiquote(list(:quasiquote, expr)), scope)

# This must also be a function
tojulia(::Val{:(=)}, args, scope) =
  :(==($(tojulia_vector(args, scope)...)))

# Syntax for vectors (useful in Julia macros)
tojulia(::Val{:vect}, args, scope) =
  Expr(:vect, tojulia_vector(args, scope)...)

# Syntax for tuples (useful in Julia macros)
tojulia(::Val{:tuple}, args, scope) =
  Expr(:tuple, tojulia_vector(args, scope)...)

# Parameters
# Given that parameters might refer to the previous ones, this needs to incrementally extend the scope

# The parameters and the body of a function, in a scope of their own, so that all
# definitions there are local, even when there are no parameters.
function_parameters(parameters, body, scope) =
  tojulia_parameters(parameters, body, new_local_scope([], [], scope))

# To handle (lambda foo (cons 1 foo)) and (lambda (foo . bar) (cons foo bar))  
tojulia_parameters(name::Symbol, body, scope) =
  let (param, body, scope) = tojulia_parameter(Val(:(...)), (name, ), body, scope)
    [param], list(:let, list(list(name, list(:list, list(:(...), name)))), body), scope
  end

tojulia_parameters(parameters::Pair, body, scope) =
  let (param, body, scope) = tojulia_parameter(unsourced(parameters.car), body, scope),
      (params, body, scope) = tojulia_parameters(parameters.cdr, body, scope)
    ([param, params...], body, scope)
  end

tojulia_parameters(parameters, body, scope) =
  isempty(parameters) ?
    ([], body, scope) :
    let p = unsourced(parameters.head),
        ps = parameters.tail
      p isa Cons && p.head === :parameters ? # We need to process the rest first
        let (params, body, scope) = tojulia_parameters(ps, body, scope),
            (param, body, scope) = tojulia_parameter(p, body, scope)
          ([param, params...], body, scope)
        end :
        let (param, body, scope) = tojulia_parameter(p, body, scope),
            (params, body, scope) = tojulia_parameters(ps, body, scope)
          ([param, params...], body, scope)
        end
    end

tojulia_parameter(name::Symbol, body, scope) =
  tojulia_var(name, scope),
  body, 
  new_local_scope([name], [missing], scope)

tojulia_parameter(p::Cons, body, scope) =
  tojulia_parameter(Val{p.head}(), p.tail, body, scope)

tojulia_parameter(::Val{:(...)}, (name,), body, scope) =
  Expr(:(...), tojulia_var(name, scope)),
  body, 
  new_local_scope([name], [missing], scope)

tojulia_parameter(::Val{:kw}, (name, init), body, scope) =
  Expr(:kw, tojulia_var(name, scope), tojulia(init, scope)),
  body,
  new_local_scope([name], [init], scope)

tojulia_parameter(::Val{:parameters}, parameters, body, scope) =
  let (params, body, scope) = tojulia_parameters(parameters, body, scope)
    Expr(:parameters, params...), body, scope
  end

tojulia(::Val{:var"&key"}, expr, body, scope) =
  let key_params = [p isa Cons && !(p.head === :(...)) ?
                      Expr(:kw, tojulia(p.head, scope), tojulia(p.tail.head, scope)) :
                      tojulia(p, scope)
                    for p in expr]
    Expr(:(parameters), key_params...)
  end

tojulia_parameter(::Val{:(::)}, (name, type), body, scope) =
  Expr(:(::), tojulia_var(name, scope), tojulia(type, scope)),
  body,
  new_local_scope([name], [missing], scope)

# Anonymous functions
tojulia(::Val{:λ}, args, scope) = 
  tojulia(Val{:lambda}(), args, scope)

#=
Anonymous functions are lowered to named closures in a let scope of their
own, so that stack frames show, e.g., sign/lambda:23 instead of #12#13.
The fresh let scope keeps same-named lambdas (same context and line) from
merging into one local function with several methods.
=#
tojulia(::Val{:lambda}, (parameters, body...), scope) =
  let (params, body, scope) = function_parameters(parameters, body_form(:lambda, body), scope),
      fname = lambda_name()
    Expr(:let, Expr(:block),
         Expr(:block,
              Expr(:(=),
                   Expr(:call, fname, params...),
                   Expr(:block, loc_or_current(body),
                        with_def(() -> tojulia(body, scope), fname))),
              fname))
  end

is_identifier(obj) = obj isa Symbol || (obj isa Cons && obj.head === :(.))

# Definitions
# The first location gives the method its line (the def form); the second
# gives the body statement its own line.
tojulia_method(name, params, body, body_scope, scope) =
  let jname = tojulia_var(name, scope)
    Expr(:(=),
         Expr(:call, jname, params...),
         Expr(:block, current_loc[], loc_or_current(body),
              with_def(() -> tojulia(body, body_scope),
                       jname isa Symbol ? jname : name)))
  end

tojulia(::Val{:def}, (sig, inits...), scope) =
  let sig = unsourced(sig),
      inits = collect(inits),
      init = length(inits) == 1 ? inits[1] : error("Incorrect number of arguments to def")
    if is_identifier(sig)
      let val = tojulia(init, value_scope(scope))
        add_binding!(sig, val, scope)
        :($(tojulia_var(sig, scope)) = $val)
      end
    elseif sig isa Cons
      if sig.head isa Symbol # A named function definition
        let (name, parameters, body) = (sig.head, sig.tail, init),
            (params, body, body_scope) = function_parameters(sig.tail, body, scope)
          add_binding!(name, JiLFunction(params, body, scope), scope)
          tojulia_method(name, params, body, body_scope, scope)
        end
      else
        tojulia(list(:def, head(sig), list(:lambda, tail(sig), init)), scope)
      end
    elseif sig isa Pair # Special-casing pairs is painful
      if sig.car isa Symbol # A named function definition
        let (name, parameters, body) = (sig.car, list(:(...), sig.cdr), init),
            (params, body, body_scope) = function_parameters(sig.cdr, body, scope)
          add_binding!(name, JiLFunction(params, body, scope), scope)
          tojulia_method(name, params, body, body_scope, scope)
        end
      else
        tojulia(list(:def, head(sig), list(:lambda, tail(sig), init)), scope)
      end
    else
      error("Unknown form $(list(:def, sig, init))")
    end
  end

tojulia(::Val{:defconst}, expr, scope) =
  Expr(:const, tojulia(Val(:def), expr, scope))

tojulia(::Val{:var"module-def"}, (mod, sig, body...), scope) =
  let (name, parameters) = (sig.head, sig.tail),
      (params, body, body_scope) = function_parameters(sig.tail, body_form(:var"module-def", body), scope)
    :($(tojulia(mod, scope)).$(tojulia_var(name, scope))($(params...),) = $(tojulia(body, body_scope)))
  end

# Conditional expressions. The located blocks let errors inside a branch
# be attributed to the branch rather than to the whole conditional.
tojulia(::Val{:if}, args, scope) =
  let (cond, conseq, altern) = checked_args(:if, args, 3)
    Expr(:if, tojulia(cond, scope),
         Expr(:block, loc_or_current(conseq), tojulia(conseq, scope)),
         Expr(:block, loc_or_current(altern), tojulia(altern, scope)))
  end

# Abstract types
tojulia(::Val{:type}, (name, supers...), scope) =
  let supers = collect(supers),
      jname = tojulia_var(name, scope),
      nsupers = length(supers)
    nsupers == 0 ?
      :(abstract type $jname end) :
      nsupers == 1 ?
        :(abstract type $jname $(tojulia(first(super), scope)) end) :
        error("Can only have one supertype!")
  end

struct_data(name_super, slots, scope) =
  let slots = collect(slots),
      (jname, super) = name_super isa Symbol ? 
                         (tojulia_var(name_super, scope), Any) : 
                         (tojulia_var(head(name_super), scope), tojulia(head(read(name_super)), scope))
    jname, super, [tojulia_var(slot, scope) for slot in slots]
  end

tojulia(::Val{:struct}, (name_super, slots...), scope) =
  let (jname, super, slots) = struct_data(name_super, slots, scope)
    :(struct $jname <: $(super); $(slots...) end)
  end

tojulia(::Val{:var"mutable-struct"}, (name_super, slots...), scope) =
  let (jname, super, slots) = struct_data(name_super, slots, scope)
    :(mutable struct $jname <: $(super); $(slots...) end)
  end

#=
Access to a struct slot needs special syntax.
For now, we might just use Julia's getfield.
=#


####################################################################
#=
Macros are an interesting challenge because we want them to accept sexps as arguments
but Julia macros want to accept Exprs as arguments.
There is a subset of macrocalls that fit that bill, e.g., those where each argument
is translatable to Julia. These cases can be treated by implementing JiL macros as
just Julia macros (modulo the lifting needed to make them toplevel, as this is mandatory
in Julia) and then we just need to translate each argument to julia before we wrap all 
of them in the Julia macrocall.
However, there are macros where the arguments are not translatable to Julia, such as
cond. In the cond case, each clause is a list of sexps but it must not be treated as a
function call, even though it resembles one.

A second problem, which I was hoping to avoid by resorting to Julia macros, is hygiene.

For now, let's just experiment a bit.
=#  

#=
Each module has its own scope, which is a global of the module so that it is saved
when the module is precompiled.
=#
find_JiL_scope(mod) =
  let scope = global_value(mod, :JiL_scope)
    scope isa ModuleScope ? scope : nothing
  end

find_or_create_JiL_scope(mod) =
  let scope = find_JiL_scope(mod)
    isnothing(scope) ?
      Core.eval(mod, :(const JiL_scope = $(new_module_scope(mod)))) :
      scope
  end

tojulia(::Val{:macro}, (name, params, body...), scope) =
  let jname = tojulia_var(name, scope),
      uniquejname = Symbol(jname, gensym()),
      macroname = Symbol("@", uniquejname),
      (juparams, body, body_scope) = function_parameters(params, body_form(:macro, body), scope),
#      mbody = :($tojulia_toplevel($(tojulia(body, scope)), __module__)),
#      newmacro = :(macro $(uniquejname)($(juparams...))
      mbody = :($with_loc(() -> $tojulia_expansion($(tojulia(body, body_scope)), __scope__, __module__), __source__)),
      newmacro = :(macro $(uniquejname)(__scope__, $(juparams...))
         esc($mbody)
      end)
    debug_lisp_to_julia && println(" => ", newmacro)
    add_binding!(name, JiLMacro(macroname, scope, params, body), scope)
    #println("Lifting $newmacro to scope $scope")
    lift!(newmacro, scope)
    if scope isa Union{ModuleScope, GlobalScope{ModuleScope}}
      lift!(:($jname = $macroname), scope)  # original name, to be used for exports
    end
    :nothing
  end

#=
tojulia_macrocall(name, jilmacro, args, scope) =
  Expr(:macrocall, name, LineNumberNode(1, :JiL), tojulia_vector(args, scope)...)
=#

#=
As discussed previously, this does not address the case that, in general, JiL macro
arguments are not proper JiL expressions. One way to solve this is to force the s-expr
structure (Cons, Pair, whatever) to enter the macro call. If Julia accepts it, then
we might have a solution.

A more serious problem is that of macros that define macros (e.g., defmacro). As
it is only by parsing the (macro foo (...) ...) form that the JiL compiler becomes aware that there
is a macro named foo and that all calls to foo are actually macrocalls, we need to
ensure that macrocalls are expanded until they cease to be macrocalls.
=#

#=
Which module should we used for the macroexpansion?
Idealy, it should be the current one, but we are still in the middle of its processing, so it does not exist yet.
An alternative is to use the module where the macro was defined.
Another alternative is to use Main.
=#

# We need a module to expand macros, even if only temporarily
module Scratch
  JiL_scope = nothing
end


# The macro is identified by the module where it was defined because its name might
# not be visible or might have other meanings in the module that is using it.
tojil_macrocall(jilmacro, args, scope) =
  Expr(:macrocall, GlobalRef(top_scope(jilmacro.scope).mod, jilmacro.name), current_loc[], scope, args...)

######################################
#=
Given that JiL macros use Julia macros, we can define macroexpand using the 
primitive macro-expansion mechanism:

(macro macro-expand (form)
  `(@macroexpand ,form))

However, Julia already has Base.macroexpand and this is going to create a conflict,
forcing users to qualify the use.

On the other hand, if we decide to implement JiL macros differently, we will have 
to change the macro-expansion, so it makes sense to have native support for it.
=#

clean_expr!(ex) = begin
  if ex isa Expr
    if ex.head === :block || ex.head === :quote
      filter!(ex.args) do x
          isa(x, Expr) && x.head === :line && return false
          isa(x, LineNumberNode) && return false
          return true
      end
    end
    for subex in ex.args
      subex isa Expr && clean_expr!(subex)
    end
    for (i, subex) in enumerate(ex.args)
      if subex isa Expr && subex.head === :block && length(subex.args) == 1
        ex.args[i] = subex.args[1]
      end
    end
  elseif ex isa Core.CodeInfo
      ex.debuginfo = Core.DebugInfo(ex.debuginfo.def) # TODO: filter partially, but keep edges
  end
  return ex
end

tojulia(::Val{:macroexpand}, (form, ), scope) =
  :(JiL.clean_expr!(@macroexpand($(tojulia_toplevel(form, scope)))))

tojulia(::Val{:macroexpand1}, (form, ), scope) =
  :(JiL.clean_expr!(@macroexpand1($(tojulia_toplevel(form, scope)))))

###########################################

tojulia(::Val{:macrolet}, (binds, body...), scope) =
  let local_scope = new_local_scope([], [], scope)
    for bind in binds
      tojulia(Val{:macro}(), bind, local_scope) # They are going to be lifted
    end
    tojulia(list(:begin, body...), local_scope)
  end

####################################################################
# Symbol Macros

tojulia(::Val{:var"symbol-macro"}, (name, body), scope) =
  let jname = tojulia_var(name, scope),
      uniquejname = Symbol(jname, gensym()),
      macroname = Symbol("@", uniquejname),
      newmacro = :(macro $(uniquejname)(__scope__)
         esc($with_loc(() -> $tojulia_expansion($(tojulia(list(:quote, body), scope)), __scope__, __module__), __source__))
      end)
    #debug_lisp_to_julia && println(" => ", newmacro)
    add_binding!(name, JiLSymbolMacro(macroname, scope, body), scope)
    scope isa ModuleScope ?
      Expr(:toplevel, newmacro, :($jname = $macroname)) :
      begin
        lift!(newmacro, scope)
        scope isa GlobalScope{ModuleScope} && lift!(:($jname = $macroname), scope)
        :nothing
      end
  end

#=
(symbol-macrolet ((x 'foo))
   (list x (let ((x 'bar)) x)))
=#
tojulia(::Val{:var"symbol-macrolet"}, (binds, body...), scope) =
  let local_scope = new_local_scope([], [], scope)
    for bind in binds
      tojulia(Val{:var"symbol-macro"}(), bind, local_scope) # They are going to be lifted
    end
    tojulia(list(:begin, body...), local_scope)
  end


# Globals
tojulia(::Val{:global}, (form, ), scope) = 
  let ast = form isa Symbol ?
              tojulia_var(form, scope) :
              tojulia(form, global_form_scope(scope)),
      name = global_name(ast),
      topscope = top_scope(scope)
    # A mere declaration must not replace, e.g., an existing macro.
    name isa Symbol && (ast isa Expr || isnothing(get_binding(name, topscope))) &&
      add_binding!(name, missing, topscope)
    :(global $ast)
  end

global_name(ast) = ast
global_name(ast::Expr) =
  ast.head in (:(=), :call, :(::), :const) ? global_name(ast.args[1]) : nothing

# Blocks
tojulia(::Val{:begin}, forms, scope) =
  Expr(:block, tojulia_body(forms, scope)...)

# assignment
# HACK This needs to check if the binding is global!!!!
tojulia(::Val{:set!}, args, scope) =
  let (var, expr) = checked_args(:set!, args, 2),
      var = tojulia_var(var, scope), # This handles tuples
      init = tojulia(expr, scope)
    islocal(var, scope) ?
     :($var = $init) :
     :(global $var = $init)
  end

# to use tuple syntax
tojulia(::Val{:values}, vals, scope) =
  Expr(:tuple, map(tojulia(scope), vals)...)


# Local scopes
tojulia(::Val{:let}, forms, scope) =
  forms[1] isa Symbol ? # Named let
    tojulia(Val(:namedlet), forms, scope) :
    let (binds, body...) = forms,
        names = [tojulia_var(head(bind), scope) for bind in binds],
        inits = [tojulia(head(tail(bind)), scope) for bind in binds],
        scope = new_local_scope(names, inits, scope)
      :(let ($(names...),) = ($(inits...),)
        $(tojulia_body(body, scope)...)
        end)
    end

tojulia(::Val{:namedlet}, (name, binds, body...), scope) =
  let name = tojulia_var(name, scope),
      names = [tojulia_var(head(bind), scope) for bind in binds],
      inits = [tojulia(head(tail(bind)), scope) for bind in binds],
      scope = new_local_scope([name, names...], [missing, inits...], scope)
    # The inits are outside of the scope of the name, hence the outer call.
    Expr(:call,
         :(let $name = missing
             $name($(names...), ) = begin
               $(tojulia_body(body, scope)...)
             end
             $name
           end),
         inits...)
  end

tojulia(::Val{:var"let*"}, (binds, body...), scope) =
  let tojulia_binds(binds, scope) = 
        isempty(binds) ?
          ([], scope) :
          let bind = head(binds),
              name = tojulia_var(head(bind), scope),
              init = tojulia(head(tail(bind)), scope),
              scope = new_local_scope([name], [init], scope),
              (julia_binds, scope) = tojulia_binds(tail(binds), scope)
            ([:($(name) = $(init)), julia_binds...], scope)
          end
    let (julia_binds, scope) = tojulia_binds(binds, scope)
      :(let $(julia_binds...)
         $(tojulia_body(body, scope)...)
        end)
    end
  end

# let already supports tuples
tojulia(::Val{:var"let-values"}, (binds, body...), scope) =
  tojulia(Val(:let), (binds, body...), scope)

# let* already supports tuples
tojulia(::Val{:var"let*-values"}, (binds, body...), scope) =
  tojulia(Val(:var"let*"), (binds, body...), scope)

tojulia(::Val{:and}, exprs, scope) =
  Expr(:&&, tojulia_vector(exprs, scope)...)
  
tojulia(::Val{:or}, exprs, scope) =
  Expr(:||, tojulia_vector(exprs, scope)...)

# Iteration

tojulia(::Val{:for}, ((name, seq), body...), scope) =
  let jname = tojulia_var(name, scope),
      jseq = tojulia(seq, scope),
      body_scope = new_local_scope([jname], [missing], scope)
    :(for $jname in $jseq; $(tojulia(body_form(:for, body), body_scope)) end)
  end

# Modules
# The forms can only be converted when the module already exists, as they depend on
# the bindings of the module and, e.g., on the macros defined by the previous forms.
tojulia(::Val{:module}, (name, forms...), scope) =
  let wrapper = GlobalRef(@__MODULE__, Symbol("@tojulia_toplevel_wrapper")),
      loc = current_loc[],
      toplevel_form(form) =
        let loc = something(sourced_loc(form), loc)
          (loc, Expr(:macrocall, wrapper, loc, form))
        end
    Expr(:module,
         true, 
         tojulia_var(name, scope),
         # JiL might not be a direct dependency of the active project.
         Expr(:block, loc, :(const JiL = $(@__MODULE__)), :(using .JiL),
              Iterators.flatmap(toplevel_form, forms)...))
  end

# The macros of the used modules are found by find_macro.
tojulia(::Val{:using}, names, scope) =
  Expr(:using, [tojulia_module_path(name, scope) for name in names]...)

tojulia_module_path(sym, scope) =
  let token = String(sym),
      parts = split(token, '.')
    Expr(:., [part == "" ? :(.) : Symbol(part) for part in parts]...)
  end

tojulia(::Val{:export}, names, scope) =
  Expr(:export, [tojulia_var(name, scope) for name in names]...)

#=
To help the generation of Julia code, we're going to provide
a kind of "inline assembly".
=#

tojulia(::Val{:julia}, (str,), scope) =
  Meta.parse(str)

#=
Scheme's try-catch:
=#

tojulia(::Val{:try}, args, scope) =
  let (expr, var, catch_expr) = checked_args(:try, args, 3)
    Expr(:try, 
         tojulia(expr, try_body_scope(scope)),
         tojulia_var(var, scope),
         Expr(:block, # Yes, the block is needed.
              tojulia(catch_expr, new_local_scope([var], [missing], scope))))
  end
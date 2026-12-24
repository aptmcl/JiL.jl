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
  # This means that the ones defined inside a toplevel form must be lifted.
  lifted_forms::Vector{Expr}
end

new_module_scope(mod) =
  ModuleScope(mod, Dict{Symbol, Any}(), Expr[])

const JiL_scope = new_module_scope(@__MODULE__)

# Whether to print the Julia code that corresponds to each JiL form.
const debug_lisp_to_julia = Ref(false)

print_scope_defs(io, defs) = begin
  for (k, v) in defs
      println(io, "  [$k => $(typeof(v))]")
    end
end

Base.show(io::IO, scope::ModuleScope) =
  begin
    println(io, "Scope:", nameof(scope.mod))
  end

#=
There must be exactly one LocalScope for each scope that the generated code creates in
Julia, because the internal definitions are declared local to it (see definition).
=#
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

# The places were already converted to Julia (see tojulia_var).
new_local_scope(places, parent) =
  LocalScope(parent, Dict{Symbol, Any}(name => variable for place in places for name in bound_names(place)))

top_scope(s::ModuleScope) = s
top_scope(s::LocalScope) = top_scope(s.parent)

#=
The scope of code that is not at toplevel but whose definitions go to the module:
the form of a global in a local scope and the body of a try at toplevel.
=#
struct GlobalScope{S<:Scope} <: Scope
  parent::S
  evaluated::Bool # Is it for an argument of, e.g., @eval, that might evaluate it in another module?
end

GlobalScope(s::Scope) = GlobalScope(s, false)

Base.show(io::IO, s::GlobalScope) = show(io, s.parent)

top_scope(s::GlobalScope) = top_scope(s.parent)

#=
The scope of the body of a macrolet. It only contains the local macros, as it does not
correspond to a scope in Julia. All other definitions go to its parent.
=#
struct MacroScope{S<:Scope} <: Scope
  parent::S
  defs::Dict{Symbol, Any}
end

Base.show(io::IO, s::MacroScope) = show(io, s.parent)

top_scope(s::MacroScope) = top_scope(s.parent)

#=
The scope of the Julia code that surrounds JiL code (see @jilLocal_str). Its variables are
not known, so it is Julia that finds out which ones are local.
=#
struct JuliaScope <: Scope
  parent::ModuleScope
end

Base.show(io::IO, s::JuliaScope) = show(io, s.parent)

top_scope(s::JuliaScope) = s.parent

# In (global (def v init)), only v is global, not the definitions in init.
value_scope(s::Scope) = s
value_scope(s::GlobalScope{LocalScope}) = s.evaluated ? s : s.parent
value_scope(s::MacroScope) = MacroScope(value_scope(s.parent), s.defs)

global_form_scope(s::GlobalScope) = s
global_form_scope(s::Union{ModuleScope, LocalScope}) = GlobalScope(s)
global_form_scope(s::MacroScope) = MacroScope(global_form_scope(s.parent), s.defs)

evaluated_scope(s::GlobalScope) = GlobalScope(s.parent, true)
evaluated_scope(s::Union{ModuleScope, LocalScope}) = GlobalScope(s, true)
evaluated_scope(s::MacroScope) = MacroScope(evaluated_scope(s.parent), s.defs)

is_evaluated(s::ModuleScope) = false
is_evaluated(s::GlobalScope) = s.evaluated || is_evaluated(s.parent)
is_evaluated(s::Scope) = is_evaluated(s.parent)

# In Julia, try creates a scope.
try_body_scope(s::Scope) = s
try_body_scope(s::ModuleScope) = GlobalScope(s)
try_body_scope(s::LocalScope) = new_local_scope([], s)
try_body_scope(s::MacroScope) = MacroScope(try_body_scope(s.parent), s.defs)

# Joins the scopes created between outer and inner that are just one scope in Julia.
join_scopes(inner, outer) =
  LocalScope(outer, joined_defs(inner, outer))

joined_defs(inner, outer) =
  inner === outer ?
    Dict{Symbol, Any}() :
    merge(joined_defs(inner.parent, outer), inner.defs)

# A module evaluates the lifted forms before the toplevel form being converted.
# The other scopes need them immediately (see tojil_macrocall).
lift!(form, scope::ModuleScope) =
  push!(scope.lifted_forms, form)
lift!(form, scope) =
  Core.eval(top_scope(scope).mod, form)

# Bindings

add_binding!(name, init, scope) =
  scope.defs[name] = init

# The binding of a name that is not a macro.
struct Variable end
const variable = Variable()

# The binding of a name that has a definition in the scope that was not yet converted.
struct Undefined end
const undefined = Undefined()

# The binding, in a local scope, of a name that was declared global there.
struct DeclaredGlobal end
const declared_global = DeclaredGlobal()

declare_global!(name, scope) = nothing
declare_global!(name, scope::LocalScope) = add_binding!(name, declared_global, scope)
declare_global!(name, scope::MacroScope) = declare_global!(name, scope.parent)

# Whether the name was already defined, thus not requiring a declaration.
is_declared(name, scope) = true
is_declared(name, scope::LocalScope) =
  let def = get(scope.defs, name, undefined)
    def !== undefined && isnothing(macro_or_nothing(def))
  end
is_declared(name, scope::MacroScope) = is_declared(name, scope.parent)

#=
An internal definition introduces a variable in its scope, even when there is another
with the same name in the scopes around it. Likewise, the definitions that should go to
the module need to say so when they are inside a scope of Julia.
=#
definition(place, scope, make_ast) =
  let names = bound_names(place),
      declared = all(name -> is_declared(name, scope), names)
    foreach(name -> add_binding!(name, variable, scope), names)
    # A field of an object is just assigned
    isempty(names) ? make_ast() : declare(make_ast(), declared, scope)
  end

declare(ast, declared, scope) = declared ? ast : Expr(:local, ast)
declare(ast, declared, scope::GlobalScope{ModuleScope}) = Expr(:global, ast)
declare(ast, declared, scope::MacroScope) = declare(ast, declared, scope.parent)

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

get_binding(name, scope::Union{LocalScope, MacroScope}) =
  get(scope.defs, name) do
    get_binding(name, scope.parent)
  end

# The variable might have been defined in Julia.
islocal(name, scope::ModuleScope) =
  haskey(scope.defs, name) || declares(scope.mod, name) ?
    false :
    error("Unbound variable $name")

islocal(name, scope::LocalScope) =
  haskey(scope.defs, name) ?
    scope.defs[name] !== declared_global :
    islocal(name, scope.parent)

get_binding(name, scope::JuliaScope) = get_binding(name, scope.parent)
islocal(name, scope::JuliaScope) = true

add_binding!(name, init, scope::GlobalScope) =
  add_binding!(name, init, top_scope(scope))
get_binding(name, scope::GlobalScope) = get_binding(name, scope.parent)
islocal(name, scope::GlobalScope) = islocal(name, scope.parent)

add_binding!(name, init, scope::MacroScope) = begin
  delete!(scope.defs, name) # It would shadow the new one.
  add_binding!(name, init, scope.parent)
end
islocal(name, scope::MacroScope) = islocal(name, scope.parent)

#=
Defined macros need to be registered so that we know what to do when they are called.
=#
# For now, nothing fancy, no phases, no hygiene, just CL-like macros
struct JiLMacro
  mod::Module # where the Julia macro is defined
  name::Symbol # of the Julia macro
  parameters::Any # The parameters and the body are only for show, and they can be any form
  body::Any
end

Base.show(io::IO, m::JiLMacro) =
  println(io, "(macro $(m.name) $(m.parameters) $(m.body))")

struct JiLSymbolMacro
  mod::Module
  name::Symbol
  body::Any
end

Base.show(io::IO, m::JiLSymbolMacro) =
  println(io, "(symbol-macro $(m.name) $(m.body))")

macro_or_nothing(def) = nothing
macro_or_nothing(def::Union{JiLMacro, JiLSymbolMacro}) = def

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

#=
The names defined by a form of a body. These need to be known before converting the
body because a variable might be assigned by a form (e.g., in a function) that is before
its definition. The ones defined by other macros are only known after converting the form.
=#
defined_names(form, scope) = Symbol[]
defined_names(form::Sourced, scope) = defined_names(unsourced(form), scope)
defined_names(form::Cons, scope) =
  let op = form.head,
      args = form.tail,
      is_jil_macro() = get_binding(op, scope) === get(JiL_scope.defs, op, nothing),
      all_names(forms) = collect(Symbol, Iterators.flatmap(form -> defined_names(form, scope), forms)),
      clauses(args) = Iterators.filter(clause -> clause isa Cons, Iterators.map(unsourced, args))
    isempty(args) ? Symbol[] :
    op in (:begin, :if) || (op in (:when, :unless) && is_jil_macro()) ? all_names(args) :
    op === :cond && is_jil_macro() ? all_names(Iterators.flatten(clauses(args))) :
    op === :def || (op === :define && is_jil_macro()) ? signature_names(args.head) :
    op === :var"define-values" && is_jil_macro() ? place_names(args.head) :
    Symbol[]
  end

# The names in a place, before being converted (see tojulia_var).
place_names(place) = Symbol[]
place_names(place::Symbol) = [place]
place_names(place::Sourced) = place_names(unsourced(place))
place_names(place::Cons) =
  place.head === :(.) ? Symbol[] :
  place.head === :(::) ? place_names(place.tail.head) :
  collect(Symbol, Iterators.flatmap(place_names, place))

signature_names(sig) = Symbol[]
signature_names(sig::Symbol) = [sig]
signature_names(sig::Sourced) = signature_names(unsourced(sig))
signature_names(sig::Cons) = is_place(sig) ? place_names(sig) : signature_names(sig.head)
signature_names(sig::Pair) = signature_names(sig.car)

announce_definitions!(forms, scope) =
  for form in forms, name in defined_names(form, scope)
    announce!(tojulia_var(name, scope), scope)
  end

announce!(name, scope::LocalScope) =
  get!(scope.defs, name, undefined)
# In a module, the name might have a meaning that is still needed, e.g., as a macro.
announce!(name, scope::ModuleScope) =
  isnothing(get_binding(name, scope)) && add_binding!(name, undefined, scope)
announce!(name, scope::MacroScope) =
  announce!(name, scope.parent)
announce!(name, scope::GlobalScope) =
  announce!(name, top_scope(scope))

# With a quoted expression, the location would be in this file and not in the user's.
located_block(statements) =
  Expr(:block, current_loc[], statements...)

# The forms that a macro creates, e.g., the step of a do, are in the line of its call and
# not in the line of the previous statement.
statement_loc(form) = nothing
statement_loc(form::List) = loc_or_current(form)

# A sequence of statements, each preceded by its source location when known.
tojulia_body(forms, scope) =
  let res = Any[]
    announce_definitions!(forms, scope)
    for form in forms
      let l = statement_loc(form)
        isnothing(l) || push!(res, l)
        push!(res, tojulia(form, scope))
      end
    end
    res
  end

# Top-level forms need to be treated specially, as they need to include 
# all lifted forms during the conversion (mainly local macros that need to be at toplevel).
tojulia_toplevel(form, scope::Scope) =
  undo_if_failed!(top_scope(scope)) do
    let ast = tojulia(form, scope)
      maybe_wrap_toplevel([take_lifted!(scope)..., loops_in_functions(ast)])
    end
  end

# A form that cannot be converted must not affect the following ones.
undo_if_failed!(f, scope::ModuleScope) =
  let defs = copy(scope.defs)
    try
      f()
    catch
      empty!(scope.lifted_forms)
      merge!(empty!(scope.defs), defs)
      rethrow()
    end
  end

tojulia_toplevel(form, mod::Module) =
  tojulia_toplevel(form, find_or_create_JiL_scope(mod))

# The forms that are inside Julia code. As these cannot have toplevel expressions, the ones
# that were lifted are immediately evaluated.
tojulia_local(forms, mod::Module) =
  let scope = find_or_create_JiL_scope(mod)
    undo_if_failed!(scope) do
      let ast = tojulia(list(:let, nil, forms...), JuliaScope(scope))
        foreach(form -> Core.eval(mod, form), take_lifted!(scope))
        ast
      end
    end
  end

take_lifted!(scope) =
  let lifted_forms = top_scope(scope).lifted_forms,
      forms = copy(lifted_forms)
    empty!(lifted_forms)
    forms
  end

# The result of a macro call. In a module, it might include lifted forms.
tojulia_expansion(form, scope::ModuleScope) =
  tojulia_toplevel(form, scope)

tojulia_expansion(form, scope) =
  tojulia(form, scope)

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


# Self-evaluating forms
tojulia(form::Number, scope) = form

tojulia(form::Char, scope) = form

tojulia(form::AbstractString, scope) = form

tojulia(form::Nil, scope) = form

tojulia(form::Array, scope) = strip_sourced(form)

export Keyword
"""
A keyword of JiL, e.g., `#:name`, whose value is itself.
"""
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

# The dots are not special, as they are a legitimate character of the names in Scheme.
tojulia_var(form::Symbol, scope) =
  form === :_ ?
    :_x :
    form

#=
Besides variables, there are other places that can be defined or assigned: variables with a
type, as in (:: x Int), fields of objects, as in (. p x), and lists of places, as in let-values.
=#
tojulia_var(form::Nil, scope) = Expr(:tuple)
tojulia_var(form::Cons, scope) =
  form.head === :(.) ? tojulia(form, scope) :
  # Otherwise, it would be a list of two places, the first one named ...
  form.head === :(...) ? syntax_error("$form is not a variable") :
  form.head === :(::) ?
    let (name, type) = checked_args(:(::), form.tail, 2)
      name isa Symbol || syntax_error("$name is not a variable")
      Expr(:(::), tojulia_var(name, scope), tojulia(type, scope))
    end :
    Expr(:tuple, [tojulia_var(place, scope) for place in form]...)
tojulia_var(form, scope) =
  syntax_error("$form is not a variable")

# Whether the form can only be a place, as the other lists might also be, e.g., signatures.
is_place(form) = form isa Symbol || (form isa Cons && form.head in (:(.), :(::)))

# The variables in a place that was already converted.
bound_names(place) = Symbol[]
bound_names(place::Symbol) = [place]
bound_names(place::Expr) =
  place.head === :tuple ? collect(Symbol, Iterators.flatmap(bound_names, place.args)) :
  place.head === :(::) ? bound_names(place.args[1]) :
  Symbol[]

has_types(place) = false
has_types(place::Expr) =
  place.head === :(::) || (place.head === :tuple && any(has_types, place.args))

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

#=
The functions used by the generated code need to be independent of the scope where it is
placed, because its variables might have the same names, e.g., list.
=#
const jil_version_ref = GlobalRef(@__MODULE__, :jil_version)
const variadic_ref = GlobalRef(@__MODULE__, :variadic)
const list_ref = GlobalRef(@__MODULE__, :list)
const cons_ref = GlobalRef(@__MODULE__, :cons)
const append_ref = GlobalRef(@__MODULE__, :append)
const list_to_vector_ref = GlobalRef(@__MODULE__, Symbol("list->vector"))
const equal_ref = GlobalRef(@__MODULE__, :(=))
const clean_expr_ref = GlobalRef(@__MODULE__, :clean_expr)

tojulia(form::GlobalRef, scope) = form

is_local_variable(name, scope::LocalScope) =
  haskey(scope.defs, name) ?
    scope.defs[name] !== declared_global :
    is_local_variable(name, scope.parent)
is_local_variable(name, scope::MacroScope) = is_local_variable(name, scope.parent)
is_local_variable(name, scope) = false

owns_binding(mod, name) =
  Base.invokelatest(isdefined, mod, name) &&
  Base.invokelatest(Base.binding_module, mod, name) === mod

# A set! that is an entire argument, instead of a part of it, does not need its block.
plain_assignment(arg) = arg
plain_assignment(form::Expr) =
  form.head === :block && length(form.args) == 1 && Meta.isexpr(form.args[1], :(=)) ? form.args[1] : form

#=
Many Julia macros analyze their arguments. Thus, the names there cannot be translated,
except the ones inside calls, because these are meant to be evaluated. Likewise, the
definitions cannot be wrapped in declarations, except in blocks, for the same reason.
=#
plain_argument(arg) = arg
plain_argument(form::Expr) =
  form.head === :call && form.args[1] == jil_version_ref ? form.args[2] :
  form.head in (:local, :global) ? (form.args[1] isa Expr ? form.args[1] : form) :
  form.head in (:tuple, :vect, :(::)) ? Expr(form.head, map(plain_argument, form.args)...) :
  form.head === :block ?
    Expr(:block, [is_declaration(arg) ? arg : plain_argument(arg) for arg in form.args]...) :
    form

is_declaration(form) = false
is_declaration(form::Expr) = form.head in (:local, :global)

# Cons means that we have a combination (either a special form, or a macro or function call)
tojulia(form::Cons, scope) =
  tojulia(form.head, form.tail, scope)

tojulia(op::Union{Cons, GlobalRef}, args, scope) = # higher-order code
  tojulia_functioncall(op, args, scope)

# Special forms are the methods for the type of the operator, e.g., Val{:if}. The others do
# not use Val because Julia would compile the conversion again for each operator.
tojulia(op::Symbol, args, scope) =
  String(op)[1] == '@' ? #julia macro
    tojulia_macrocall(op, args, scope) :
  op in special_forms && !is_shadowed(op, scope) ?
    tojulia(Val(op), args, scope) :
    to_julia_op_bound_to(op, get_binding(op, scope), args, scope)

# These look like functions, so the ones defined by the user are used instead.
const function_forms = (:(=), :values, :vect, :tuple)

# These can only be used at toplevel. Elsewhere, a variable with the same name can be called.
const toplevel_forms = (:type, :struct, :var"mutable-struct", :module, :using, :export)

is_shadowed(op, scope) =
  op in function_forms ? is_local(op, scope) || is_redefined(op, top_scope(scope)) :
  op in toplevel_forms && is_local(op, scope)

# Whether the name is a local variable or macro.
is_local(name, scope::Union{ModuleScope, JuliaScope}) = false
is_local(name, scope::LocalScope) =
  haskey(scope.defs, name) ?
    scope.defs[name] !== declared_global :
    is_local(name, scope.parent)
is_local(name, scope::MacroScope) = haskey(scope.defs, name) || is_local(name, scope.parent)
is_local(name, scope::GlobalScope) = !scope.evaluated && is_local(name, scope.parent)

# The JiL module also defines functions with these names, for their higher-order uses.
is_redefined(op, scope) =
  scope !== JiL_scope &&
  (haskey(scope.defs, op) ||
   declares(scope.mod, op) && global_value(scope.mod, op) !== global_value(JiL_scope.mod, op))

# It would be impossible to call the function or macro.
check_redefinition(name, scope) =
  name in special_forms && !(name in function_forms) && (is_global(scope) || !(name in toplevel_forms)) &&
    syntax_error("$name is a special form, so it cannot be redefined")

to_julia_op_bound_to(op, init::JiLMacro, args, scope) =
  tojil_macrocall(init, args, scope)

to_julia_op_bound_to(op, init::Any, args, scope) =
  tojulia_functioncall(op, args, scope)

# The Julia macros that evaluate their arguments at toplevel.
const toplevel_macros = Symbol.(("@eval", "@everywhere"))

# The Julia macros that evaluate their arguments in a new scope. For all others, the
# definitions in the arguments belong to the scope of the macro call.
const scoped_macros =
  Symbol.(("@testset", "@async", "@task", "@sync", "@spawn", "@spawnat", "@fetch", "@fetchfrom", "@lock"))

# The Julia macros that do not evaluate their arguments or expect them to fail. The definitions there
# cannot be documented, because they might not exist.
const undefining_macros = Symbol.(("@macroexpand", "@macroexpand1", "@test_throws"))

macro_arguments_scope(op, scope) =
  op in toplevel_macros ? evaluated_scope(scope) :
  op in scoped_macros ? new_local_scope([], scope) :
  scope

tojulia_macrocall(op, args, scope) =
  let args = tojulia_vector(args, macro_arguments_scope(op, scope)),
      is_toplevel = op in toplevel_macros,
      # The toplevel macros define the names themselves, maybe in another module
      globals = is_toplevel ? Symbol[] : collect(Symbol, Iterators.flatmap(global_names, args)),
      call(args) = Expr(:macrocall, tojulia(op, scope), current_loc[],
                        # An isolated name might not be a variable, e.g., in (@isdefined floor)
                        map(plain_argument ∘ plain_assignment, args)...),
      # Macros such as @inline and @kwdef need the definition itself
      ast = is_toplevel || isempty(args) || !is_documented(args[end]) ?
              call(args) :
              let documented_ast = args[end],
                  ast = call([args[1:end-1]; definition_of(documented_ast)])
                op in undefining_macros ? ast : documented_macrocall(ast, documented_ast)
              end
    isempty(globals) ? ast : Expr(:block, Expr(:global, globals...), ast)
  end

tojulia_functioncall(op, args, scope) =
  let f = tojulia(op, scope),
      args = tojulia_vector(args, scope)
    Expr(:call, is_comparison(op) && needs_chaining(args) ? Expr(:call, variadic_ref, f) : f, args...)
  end

is_comparison(op) = false
is_comparison(op::Symbol) = op in comparison_names

needs_chaining(args) = !(length(args) in (1, 2)) || any(is_splat, args)

is_splat(arg) = Meta.isexpr(arg, :(...))


tojulia(::Val{:(.)}, (inst, field), scope) =
  Expr(:(.), tojulia(inst, scope), QuoteNode(field))

# In Julia, a type declaration or assertion, depending on the context.
tojulia(::Val{:(::)}, args, scope) =
  Expr(:(::), tojulia_vector(checked_args(:(::), args, 2), scope)...)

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
  let args = tojulia_vector(args, scope)
    needs_chaining(args) ?
      Expr(:call, equal_ref, args...) :
      :(==($(args...)))
  end

# Syntax for vectors (useful in Julia macros)
tojulia(::Val{:vect}, args, scope) =
  Expr(:vect, tojulia_vector(args, scope)...)

# The macros of JiL expand to %vect because the user might define another vect.
tojulia(::Val{Symbol("%vect")}, args, scope) =
  tojulia(Val(:vect), args, scope)

# Syntax for tuples (useful in Julia macros)
tojulia(::Val{:tuple}, args, scope) =
  Expr(:tuple, tojulia_vector(args, scope)...)

# Parameters
# Given that parameters might refer to the previous ones, this needs to incrementally extend the scope

# The parameters and the body of a function, in a scope of their own, so that all
# definitions there are local, even when there are no parameters.
function_parameters(parameters, body, scope) =
  let (params, body, body_scope) = tojulia_parameters(parameters, body, new_local_scope([], scope)),
      body_scope = join_scopes(body_scope, scope)
    announce_definitions!((body,), body_scope)
    params, body, body_scope
  end

# To handle (lambda foo (cons 1 foo)) and (lambda (foo . bar) (cons foo bar))  
tojulia_parameters(name::Symbol, body, scope) =
  let (param, body, scope) = tojulia_parameter(Val(:(...)), (name, ), body, scope)
    [param], list(:let, list(list(name, list(list_ref, list(:(...), name)))), body), scope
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
  let place = tojulia_var(name, scope)
    place, body, new_local_scope([place], scope)
  end

const parameter_forms = (:(...), :(::), :kw, :parameters)

tojulia_parameter(p, body, scope) =
  p isa Cons && p.head in parameter_forms ?
    tojulia_parameter(Val(p.head), p.tail, body, scope) :
    syntax_error("$p is not a parameter")

tojulia_parameter(::Val{:(...)}, (name,), body, scope) =
  let place = tojulia_var(name, scope)
    Expr(:(...), place), body, new_local_scope([place], scope)
  end

tojulia_parameter(::Val{:kw}, (name, init), body, scope) =
  let place = tojulia_var(name, scope)
    Expr(:kw, place, default_value(init, scope)), body, new_local_scope([place], scope)
  end

# Julia moves the default value to another method. Thus, its definitions need their own scope.
default_value(init, scope) =
  let scope = new_local_scope([], scope),
      value = tojulia(init, scope)
    isempty(scope.defs) ? value : Expr(:let, Expr(:block), Expr(:block, value))
  end

tojulia_parameter(::Val{:parameters}, parameters, body, scope) =
  let (params, body, scope) = tojulia_parameters(parameters, body, scope)
    Expr(:parameters, params...), body, scope
  end

tojulia_parameter(::Val{:(::)}, (name, type), body, scope) =
  let place = tojulia_var(name, scope)
    Expr(:(::), place, tojulia(type, scope)), body, new_local_scope([place], scope)
  end

# Anonymous functions
tojulia(::Val{:λ}, args, scope) = 
  tojulia(Val{:lambda}(), args, scope)

#=
Anonymous functions are lowered to named closures in a let scope of their
own, so that stack frames show, e.g., sign/lambda:23 instead of #12#13.
The fresh let scope and the declaration keep same-named lambdas (same context
and line) from merging into one local function with several methods.
=#
tojulia(::Val{:lambda}, (parameters, body...), scope) =
  let (params, body, scope) = function_parameters(parameters, body_form(:lambda, body), scope),
      fname = lambda_name()
    Expr(:let, Expr(:block),
         Expr(:block,
              Expr(:local,
                   Expr(:(=),
                        Expr(:call, fname, params...),
                        Expr(:block, loc_or_current(body),
                             with_def(() -> tojulia(body, scope), fname)))),
              fname))
  end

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

function_definition(name::Symbol, parameters, body, scope) =
  let (params, body, body_scope) = function_parameters(parameters, body, scope)
    check_redefinition(name, scope)
    definition(tojulia_var(name, scope), scope,
               () -> tojulia_method(name, params, body, body_scope, scope))
  end
# Instead of a name, another signature, e.g., (def ((adder x) y) (+ x y))
function_definition(sig, parameters, body, scope) =
  tojulia(list(:def, sig, list(:lambda, parameters, body)), scope)

variable_definition(sig, init, scope) =
  let val = tojulia(init, value_scope(scope)),
      place = tojulia_var(sig, scope)
    definition(place, scope, () -> :($place = $val))
  end

# The signature is a pair when it ends in a rest parameter, e.g., (def (f . args) args)
tojulia_def(sig, init, scope) = error("Unknown form $(list(:def, sig, init))")
tojulia_def(sig::Symbol, init, scope) = variable_definition(sig, init, scope)
tojulia_def(sig::Union{Cons, Pair}, init, scope) =
  is_place(sig) ?
    variable_definition(sig, init, scope) :
    function_definition(head(sig), tail(sig), init, scope)

tojulia(::Val{:def}, (sig, forms...), scope) =
  let (doc, inits) = doc_and_forms(forms, 1)
    length(inits) == 1 || error("Incorrect number of arguments to def")
    documented(doc, tojulia_def(unsourced(sig), inits[1], scope), scope)
  end

#=
Documentation. A definition might have a string before its body, e.g., (def (f x) "Return x." x),
that becomes a docstring of Julia. These belong to a module, so the ones of the internal
definitions are ignored.
=#

# The documentation, if there is any, and the other forms, which must be at least n.
doc_and_forms(forms, n) =
  let forms = collect(Any, forms)
    isempty(forms) ? (nothing, forms) : doc_and_forms(forms[1], forms, n)
  end
doc_and_forms(form, forms, n) = (nothing, forms)
doc_and_forms(form::AbstractString, forms, n) =
  length(forms) > n ? (form, forms[2:end]) : (nothing, forms)

const doc_ref = GlobalRef(Core, Symbol("@doc"))

doc_call(doc, ast) = Expr(:macrocall, doc_ref, current_loc[], doc, ast)

documented(doc::Nothing, ast, scope) = ast
documented(doc, ast, scope) =
  let object = documentable(ast)
    is_global(scope) && can_be_documented(object) ?
      Expr(:block, marked(ast), doc_call(doc, object), global_name(ast)) :
      ast
  end

#=
The documentation comes after the definition, and only mentions its name or signature, because
@doc does not accept all definitions, e.g., the ones inside the call of a macro such as @time, and
does not see the signature of the ones that are declared as global. The definition has the mark of
Core.@__doc__, so that it can also be the argument of an explicit @doc. The value is
explicit because the one of @doc depends on the version of Julia. Thus, there are two cases:

  begin definition; @doc doc object; name end
  begin local value; value = definition; @doc doc object; value end
=#
marked(ast) = Expr(:block, Expr(:meta, :doc), ast)

is_documented(ast) =
  Meta.isexpr(ast, :block) && length(ast.args) in (3, 4) &&
  Meta.isexpr(ast.args[end-1], :macrocall, 4) && ast.args[end-1].args[1] == doc_ref

marked_definition(form) = form.head === :(=) ? form.args[2] : form
definition_of(documented_ast) = marked_definition(documented_ast.args[end-2]).args[2]

# What is defined: a signature or a name.
documentable(ast) = ast
documentable(ast::Expr) =
  ast.head in (:(=), :const, :global, :abstract, :(<:), :(::)) ? documentable(ast.args[1]) :
  ast.head === :struct ? documentable(ast.args[2]) :
  ast

# The others are, e.g., the fields of an object.
can_be_documented(object) = object isa Symbol || Meta.isexpr(object, (:call, :where))

# Applies the function to the definition, preserving its documentation.
map_definition(f, ast) =
  is_documented(ast) ?
    let (declarations..., form, doc, value) = ast.args,
        definition = marked(f(definition_of(ast)))
      Expr(:block, declarations..., form.head === :(=) ? :($value = $definition) : definition, doc, value)
    end :
    f(ast)

# The value is the one of the macro call, e.g., the time, in @elapsed, except when Julia does not
# allow the definition to be the value of a variable.
documented_macrocall(ast, documented_ast) =
  let doc = documented_ast.args[end-1],
      name = documented_ast.args[end],
      value = gensym(:value)
    definition_of(documented_ast).head in (:const, :struct, :abstract) ?
      Expr(:block, marked(ast), doc, name) :
      Expr(:block, Expr(:local, value), :($value = $(marked(ast))), doc, value)
  end

# To support define-values. Similar to def, but for several names.
tojulia(::Val{:var"def-values"}, (places, expr), scope) =
  let place = Expr(:tuple, [tojulia_var(place, scope) for place in places]...),
      val = tojulia(expr, value_scope(scope)),
      names = bound_names(place),
      undeclared = filter(name -> !is_declared(name, scope), names),
      ast = :($place = $val)
    foreach(name -> add_binding!(name, variable, scope), names)
    isempty(undeclared) ?
      declare(ast, true, scope) :
      Expr(:block, Expr(:local, undeclared...), ast)
  end

tojulia(::Val{:defconst}, args, scope) =
  map_definition(ast -> Expr(:const, ast.head === :global ? ast : plain_argument(ast)),
                 tojulia(Val(:def), args, scope))

tojulia(::Val{:var"module-def"}, (mod, sig, body...), scope) =
  let (name, parameters) = (sig.head, sig.tail),
      (params, body, body_scope) = function_parameters(sig.tail, body_form(:var"module-def", body), scope)
    Expr(:(=),
         Expr(:call, Expr(:., tojulia(mod, scope), QuoteNode(tojulia_var(name, scope))), params...),
         located_block([tojulia(body, body_scope)]))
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
  let (doc, supers) = doc_and_forms(supers, 0),
      (jname, super) = type_data(name, supers, scope)
    documented(doc, :(abstract type $jname <: $super end), scope)
  end

# The supertype might be in a list with the name, as in struct, or after the name.
type_data(name::Symbol, supers, scope) =
  length(supers) > 1 ?
    syntax_error("Can only have one supertype") :
    (type_name(name, scope), isempty(supers) ? Any : tojulia(first(supers), scope))
type_data(name_super, supers, scope) =
  let (name, super) = checked_args(:type, name_super, 2)
    type_data(name, [super, supers...], scope)
  end

type_name(name, scope) = begin
  check_redefinition(name, scope)
  tojulia_var(name, scope)
end

struct_data(name::Symbol, slots, scope) =
  type_name(name, scope), Any, [struct_field(slot, scope) for slot in slots]
struct_data(name_super, slots, scope) =
  let (name, super) = checked_args(:struct, name_super, 2),
      (jname, _, fields) = struct_data(name, slots, scope)
    jname, tojulia(super, scope), fields
  end

# The name of the field, which might have a type, e.g., (:: x Int)
struct_field(slot, scope) =
  let place = tojulia_var(slot, scope)
    place isa Symbol || Meta.isexpr(place, :(::)) ?
      place :
      syntax_error("$slot is not a field")
  end

tojulia(::Val{:struct}, args, scope) = tojulia_struct(false, args, scope)
tojulia(::Val{:var"mutable-struct"}, args, scope) = tojulia_struct(true, args, scope)

tojulia_struct(is_mutable, (name_super, slots...), scope) =
  let (doc, slots) = doc_and_forms(slots, 0),
      (jname, super, fields) = struct_data(name_super, slots, scope)
    documented(doc, Expr(:struct, is_mutable, Expr(:<:, jname, super), located_block(fields)), scope)
  end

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

tojulia(::Val{:macro}, (name, params, forms...), scope) =
  let (doc, forms) = doc_and_forms(forms, 1),
      (juparams, body, body_scope) = function_parameters(params, body_form(:macro, forms), scope),
      jname = tojulia_var(name, scope),
      (macroname, newmacro) = julia_macro(jname, juparams, tojulia(body, body_scope))
    check_redefinition(name, scope)
    add_binding!(name, JiLMacro(top_scope(scope).mod, macroname, params, body), scope)
    lift_macro!(newmacro, jname, macroname, doc, scope)
    nothing
  end

# The name and the definition of the Julia macro that implements a JiL macro. The name is
# unique because there might be several macros with the same name, e.g., in different scopes.
julia_macro(name, params, expansion) =
  let uniquename = Symbol(name, gensym()),
      expansion = :($with_loc(() -> $tojulia_expansion($expansion, __scope__), __source__)),
      newmacro = :(macro $(uniquename)(__scope__, $(params...))
         esc($expansion)
      end)
    debug_lisp_to_julia[] && println(" => ", newmacro)
    Symbol("@", uniquename), newmacro
  end

lift_macro!(newmacro, name, macroname, doc, scope) = begin
  lift!(newmacro, scope)
  # Original name, to be used for exports. It is not constant because it might be defined again
  # as something else. It always waits for the end of the conversion of
  # the toplevel form, because the module would keep the name if the conversion failed.
  if is_global(scope)
    lift!(:($name = $macroname), top_scope(scope))
    isnothing(doc) || lift!(doc_call(doc, name), top_scope(scope))
  end
end

# Whether the definitions in the scope go to the module.
is_global(scope) = true
is_global(scope::LocalScope) = false
is_global(scope::MacroScope) = is_global(scope.parent)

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

# The macro is identified by the module where it was defined because its name might
# not be visible or might have other meanings in the module that is using it.
tojil_macrocall(jilmacro, args, scope::ModuleScope) =
  Expr(:macrocall, GlobalRef(jilmacro.mod, jilmacro.name), current_loc[], scope, args...)

#=
When it is not at toplevel, the macro is immediately expanded, because the forms after
it need to know what it defines (e.g., variables, for set!, or macros). It is called in
the latest world, the first one where it exists if it was defined in the same form.
=#
tojil_macrocall(jilmacro, args, scope) = begin
  eval_lifted!(scope) # The macro might be one of the lifted forms.
  let macro_function = Base.invokelatest(getglobal, jilmacro.mod, jilmacro.name)
    with_load_error(current_loc[]) do
      unescaped(Base.invokelatest(macro_function, current_loc[], top_scope(scope).mod, scope, args...))
    end
  end
end

# Just like Julia does, report the location of the innermost macro call that failed.
with_load_error(f, loc) =
  try
    f()
  catch e
    e isa LoadError ? rethrow() : rethrow(LoadError(string(loc.file), loc.line, e))
  end

# Except for the names of the macros (see lift_macro!).
eval_lifted!(scope) =
  let top = top_scope(scope),
      forms = take_lifted!(top),
      is_macro(form) = Meta.isexpr(form, :macro)
    append!(top.lifted_forms, filter(!is_macro, forms))
    foreach(form -> Core.eval(top.mod, form), filter(is_macro, forms))
  end

unescaped(ast::Expr) = ast.head === :escape ? ast.args[1] : ast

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

# The same code without line numbers and without the blocks that only have one form.
clean_expr(form) = form
clean_expr(ast::Expr) =
  let is_line(form) = form isa LineNumberNode,
      args = map(clean_expr, ast.head in (:block, :quote) ? filter(!is_line, ast.args) : ast.args)
    Expr(ast.head, map(unwrapped_block, args)...)
  end

unwrapped_block(form) = Meta.isexpr(form, :block, 1) ? form.args[1] : form

tojulia(::Val{:macroexpand}, (form, ), scope) =
  expansion_call("@macroexpand", form, scope)

tojulia(::Val{:macroexpand1}, (form, ), scope) =
  expansion_call("@macroexpand1", form, scope)

expansion_call(expander, form, scope) =
  Expr(:call, clean_expr_ref,
       Expr(:macrocall, GlobalRef(Base, Symbol(expander)), current_loc[], tojulia_toplevel(form, scope)))

###########################################

tojulia(::Val{:macrolet}, (binds, body...), scope) =
  let local_scope = new_local_scope([], scope)
    for bind in binds
      tojulia(Val{:macro}(), bind, local_scope) # They are going to be lifted
    end
    tojulia(list(:begin, body...), MacroScope(scope, local_scope.defs))
  end

####################################################################
# Symbol Macros

tojulia(::Val{:var"symbol-macro"}, (name, forms...), scope) =
  let (doc, bodies) = doc_and_forms(forms, 1),
      (body,) = checked_args(:var"symbol-macro", bodies, 1),
      jname = tojulia_var(name, scope),
      (macroname, newmacro) = julia_macro(jname, (), tojulia(list(:quote, body), scope))
    add_binding!(name, JiLSymbolMacro(top_scope(scope).mod, macroname, body), scope)
    lift_macro!(newmacro, jname, macroname, doc, scope)
    nothing
  end

#=
(symbol-macrolet ((x 'foo))
   (list x (let ((x 'bar)) x)))
=#
tojulia(::Val{:var"symbol-macrolet"}, (binds, body...), scope) =
  let local_scope = new_local_scope([], scope)
    for bind in binds
      tojulia(Val{:var"symbol-macro"}(), bind, local_scope) # They are going to be lifted
    end
    tojulia(list(:begin, body...), MacroScope(scope, local_scope.defs))
  end


# Globals
tojulia(::Val{:global}, (form, ), scope) =
  map_definition(ast -> tojulia_global(ast, scope),
                 form isa Symbol ?
                   tojulia_var(form, scope) :
                   plain_assignment(tojulia(form, global_form_scope(scope))))

tojulia_global(ast, scope) =
  let name = global_name(ast),
      topscope = top_scope(scope)
    # A mere declaration must not replace, e.g., an existing macro.
    if name isa Symbol && (ast isa Expr || isnothing(get_binding(name, topscope)))
      add_binding!(name, variable, topscope)
      declare_global!(name, scope)
    end
    declared_as_global(ast)
  end

declared_as_global(ast::Symbol) = Expr(:global, ast)
declared_as_global(ast::Expr) =
  ast.head === :global ? ast :
  ast.head === :const ? Expr(:const, declared_as_global(ast.args[1])) :
  Expr(:global, ast)
declared_as_global(ast) = ast # e.g., from the definition of a macro

global_name(ast) = ast
global_name(ast::Expr) =
  ast.head in (:(=), :call, :(::), :const, :global) ? global_name(ast.args[1]) : nothing

# The names declared by a global, which are several when it comes from define-values.
global_names(ast) = ()
global_names(ast::Expr) =
  is_documented(ast) ? global_names(definition_of(ast)) :
  ast.head === :global ?
    let form = ast.args[1]
      Meta.isexpr(form, :(=)) && Meta.isexpr(form.args[1], :tuple) ?
        bound_names(form.args[1]) :
        filter(name -> name isa Symbol, [global_name(form)])
    end :
    ()

# Blocks
tojulia(::Val{:begin}, forms, scope) =
  Expr(:block, tojulia_body(forms, scope)...)

# assignment
tojulia(::Val{:set!}, args, scope) =
  let (var, expr) = checked_args(:set!, args, 2),
      var = tojulia_var(var, scope), # This handles tuples
      init = tojulia(expr, scope)
    # The block is needed because, e.g., (x = 1,) is a named tuple in Julia
    is_evaluated(scope) ?
      Expr(:block, [Expr(:global, name) for name in bound_names(var) if !islocal(name, scope)]..., :($var = $init)) :
      Expr(:block, :($(assigned_place(var, scope)) = $init))
  end

assigned_place(var::Symbol, scope) =
  islocal(var, scope) ? var : GlobalRef(top_scope(scope).mod, var)
assigned_place(var::Expr, scope) =
  var.head === :tuple ? Expr(:tuple, [assigned_place(arg, scope) for arg in var.args]...) :
  # In Julia, this would declare the type of the variable
  var.head === :(::) ? syntax_error("set! cannot change the type of $(var.args[1])") :
  var

# to use tuple syntax
tojulia(::Val{:values}, vals, scope) =
  Expr(:tuple, map(tojulia(scope), vals)...)


# Local scopes
tojulia(::Val{:let}, forms, scope) =
  forms[1] isa Symbol ? # Named let
    tojulia_named_let(forms, scope) :
    let (binds, body...) = forms,
        (names, inits) = tojulia_bindings(binds, scope),
        scope = new_local_scope(names, scope)
      Expr(:let, simultaneous_assignment(names, inits), located_block(tojulia_body(body, scope)))
    end

# The places and the initial values.
tojulia_bindings(binds, scope) =
  [tojulia_var(head(bind), scope) for bind in binds],
  [tojulia(head(tail(bind)), scope) for bind in binds]

tojulia_named_let((name, bindings, body...), scope) =
  let name = tojulia_var(name, scope),
      (names, inits) = tojulia_bindings(bindings, scope),
      scope = new_local_scope(names, new_local_scope([name], scope)),
      body = Expr(:block, tojulia_body(body, scope)...),
      # A variable with the same name makes the loop inaccessible.
      name = any(var -> binds(name, var), names) ? gensym(name) : name,
      loop = NamedLet(name, map(_ -> gensym(name), names), gensym(name)),
      loop_body = redefines(name, body) || has_jumps(body) ? body : loop_tail_calls(body, loop),
      # As in the other loops, a type means that the value is converted
      params = any(has_types, names) ? map(_ -> gensym(name), names) : names
    refers_to(name, loop_body) || has_jumps(body) ?
      # The inits are outside of the scope of the name, hence the outer call.
      Expr(:call,
           named_function(name, params,
                          loop_body !== body ? loop_expr(loop, names, params, loop_body) :
                          params !== names ? Expr(:let, simultaneous_assignment(names, params), body) :
                          body),
           inits...) :
      loop_expr(loop, names, inits, loop_body)
  end

#=
Julia does not optimize tail calls, so a named let cannot be just a recursive function,
as it would overflow the stack after some tens of thousands of iterations. Instead, each
call in tail position updates the state of the loop and starts another iteration. The
variables are initialized from that state, because each iteration needs new ones, as they
might be captured by closures. The function is only needed for the other uses of the name.

This is done after the conversion to Julia, when there are no more macros to expand.
=#
struct NamedLet
  name::Symbol
  state::Vector{Symbol}
  label::Symbol # Only used by inner loops, as a continue there would be for them.
end

loop_expr(loop, names, inits, body) =
  let result = gensym(:result),
      iteration = Expr(:let, simultaneous_assignment(names, loop.state), body),
      label = refers_to(loop.label, body) ? [Expr(:symboliclabel, loop.label)] : []
    # Some Julia macros, e.g., @testset, accept a block but not a let.
    Expr(:block,
         Expr(:let, simultaneous_assignment(loop.state, inits),
              Expr(:block,
                   Expr(:local, result),
                   Expr(:while, true,
                        Expr(:block, Expr(:(=), result, iteration), Expr(:break), label...)),
                   result)))
  end

is_loop_block(ast) =
  ast.head === :block && length(ast.args) == 3 &&
  ast.args[1] == Expr(:local, ast.args[3]) && Meta.isexpr(ast.args[2], :while)

simultaneous_assignment(places, vals) =
  # In a tuple, an assignment would become the field of a named tuple.
  let as_value(val) = Meta.isexpr(val, :(=)) ? Expr(:block, val) : val
    Expr(:(=), Expr(:tuple, places...), Expr(:tuple, map(as_value, vals)...))
  end

named_function(name, params, body) =
  Expr(:let, Expr(:block),
       Expr(:block,
            Expr(:local, Expr(:(=), Expr(:call, name, params...), Expr(:block, current_loc[], body))),
            name))

#=
Julia only compiles some of the toplevel forms, e.g., not the ones that define functions
or globals, so their loops would be slow. The inits are outside of the scope of the loop,
hence the arguments.
=#
loops_in_functions(ast) = ast
loops_in_functions(ast::Expr) =
  is_function(ast) ? ast :
  ast.head === :let && Meta.isexpr(ast.args[2], :block) && is_loop_block(ast.args[2]) ?
    let (state, inits) = ast.args[1].args
      Expr(:call, Expr(:->, state, Expr(:block, ast.args[2])), map(loops_in_functions, inits.args)...)
    end :
    Expr(ast.head, map(loops_in_functions, ast.args)...)

# Replaces the calls that are in tail position.
loop_tail_calls(ast, loop, jump=Expr(:continue)) = ast
loop_tail_calls(ast::Expr, loop, jump=Expr(:continue)) =
  let in_tail(ast) = loop_tail_calls(ast, loop, jump),
      (head, args) = (ast.head, ast.args)
    is_iteration(ast, loop) ?
      Expr(:block, simultaneous_assignment(loop.state, args[2:end]), jump) :
    is_loop_block(ast) ? inner_loop_tail_calls(ast, loop) :
    isempty(args) || (head === :let && shadows(loop.name, ast)) ? ast :
    head in (:block, :let, :&&, :||) ? Expr(head, args[1:end-1]..., in_tail(args[end])) :
    head in (:if, :elseif) ? Expr(head, args[1], map(in_tail, args[2:end])...) :
    ast
  end

# The result of the inner loop is also the result of the outer one.
inner_loop_tail_calls(ast, loop) =
  let (declaration, inner, result) = ast.args,
      (assignment, others...) = inner.args[2].args,
      iteration = loop_tail_calls(assignment.args[2], loop, Expr(:symbolicgoto, loop.label))
    Expr(:block,
         declaration,
         Expr(:while, true, Expr(:block, Expr(:(=), result, iteration), others...)),
         result)
  end

# With any other number of arguments, the call must fail.
is_iteration(ast, loop) =
  ast.head === :call &&
  ast.args[1] === loop.name &&
  length(ast.args) - 1 == length(loop.state) &&
  !any(arg -> Meta.isexpr(arg, (:..., :kw, :parameters)), ast.args)

# Whether the expression uses the name, unless it is for another variable.
refers_to(name, ast) = ast === name
refers_to(name, ast::Expr) =
  any(arg -> refers_to(name, arg),
      ast.head === :let && shadows(name, ast) ? binding_inits(ast.args[1]) : ast.args)

# Whether the expression might change the variable or create another in the same scope.
redefines(name, ast) = false
redefines(name, ast::Expr) =
  ast.head === :let && shadows(name, ast) ?
    any(init -> redefines(name, init), binding_inits(ast.args[1])) :
    (ast.head in (:(=), :local, :global, :function) && binds(name, ast.args[1])) ||
    any(arg -> redefines(name, arg), ast.args)

# Whether the let has its own variable with that name.
shadows(name, ast) =
  let (bindings, body) = ast.args
    any(binding -> binds(name, binding), let_bindings(bindings)) || declares_local(name, body)
  end

let_bindings(ast) = Meta.isexpr(ast, :block) ? ast.args : [ast]
binding_inits(ast) =
  [binding.args[2] for binding in let_bindings(ast) if Meta.isexpr(binding, :(=))]

# Whether the place, or the definition, is for that name.
binds(name, ast) = ast === name
binds(name, ast::Expr) =
  ast.head in (:(=), :call, :(::), :where, :...) ? binds(name, ast.args[1]) :
  ast.head in (:tuple, :parameters) && any(arg -> binds(name, arg), ast.args)

declares_local(name, ast) = false
declares_local(name, ast::Expr) =
  ast.head === :local ? any(arg -> binds(name, arg), ast.args) :
  !creates_scope(ast) && any(arg -> declares_local(name, arg), ast.args)

creates_scope(ast) =
  ast.head in (:let, :for, :while, :try) || is_function(ast)

is_function(ast) =
  ast.head in (:function, :->) || (ast.head === :(=) && Meta.isexpr(ast.args[1], (:call, :where)))

# Whether there are jumps written in Julia, e.g., (julia "return 1"), that are relative
# to the function.
has_jumps(ast, jumps=()) = false
has_jumps(ast::Expr, jumps=(:return, :break, :continue)) =
  ast.head in jumps ||
  # Only a return can leave another loop.
  let jumps = ast.head in (:for, :while) ? (:return,) : jumps
    !is_function(ast) && any(arg -> has_jumps(arg, jumps), ast.args)
  end

tojulia(::Val{:var"let*"}, (binds, body...), scope) =
  let tojulia_binds(binds, scope) = 
        isempty(binds) ?
          ([], scope) :
          let bind = head(binds),
              name = tojulia_var(head(bind), scope),
              init = tojulia(head(tail(bind)), scope),
              scope = new_local_scope([name], scope),
              (julia_binds, scope) = tojulia_binds(tail(binds), scope)
            ([:($(name) = $(init)), julia_binds...], scope)
          end
    let (julia_binds, body_scope) = tojulia_binds(binds, scope)
      Expr(:let, Expr(:block, julia_binds...),
           located_block(tojulia_body(body, join_scopes(body_scope, scope))))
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
      body_scope = new_local_scope([jname], scope)
    Expr(:for, Expr(:(=), jname, jseq),
         located_block(tojulia_body((body_form(:for, body),), body_scope)))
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
  let (expr, var, catch_expr) = checked_args(:try, args, 3),
      exception = gensym(:exception) # Julia's catch would assign an outer variable
    Expr(:try, 
         Expr(:block, tojulia_body((expr,), try_body_scope(scope))...),
         exception,
         Expr(:block, # Yes, the block is needed.
              tojulia(list(:let, list(list(var, exception)), catch_expr), scope)))
  end

# The names of the special forms, from the methods defined above.
const special_forms =
  Set{Symbol}(only(Base.unwrap_unionall(method.sig).parameters[2].parameters)
              for method in methods(tojulia, (Val, Any, Any)))

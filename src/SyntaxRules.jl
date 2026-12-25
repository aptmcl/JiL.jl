#=
The macros defined by patterns and templates, as in R7RS:

  (define-syntax swap!
    (syntax-rules ()
      ((_ a b) (let ((temp a)) (set! a b) (set! b temp)))))

They are hygienic, contrary to all other macros of JiL (see Alias, in ToJulia.jl).
=#

struct SyntaxRule
  pattern::Any # without the name of the macro
  template::Any
  parsed::Any # The template after the analysis of its ellipses
  inserted::Set{Symbol} # The names in the template that are replaced by aliases
end

struct SyntaxRules
  ellipsis::Union{Symbol, Nothing}
  literals::Vector{Symbol}
  rules::Vector{SyntaxRule}
  scope::Scope # where the macro is defined
end

Base.show(io::IO, rule::SyntaxRule) =
  print(io, list(cons(:_, rule.pattern), rule.template))
Base.show(io::IO, rules::SyntaxRules) =
  print(io, list(:var"syntax-rules", something(rules.ellipsis, :...), list(rules.literals...), rules.rules...))

#=
Whether the expansion of the macro might refer to the local variable, even when it is through
other macros, whose scope might not be visible, e.g., because it is the one of a let-syntax.
=#
uses_local(def::Union{JiLSyntax, JiLSymbolMacro}, name) = uses_local(def, name, Set{Any}())
uses_local(def, name, visited) = false
uses_local(def::JiLSyntax, name, visited) =
  let rules = def.rules
    !(rules in visited || rules.scope isa ModuleScope) &&
      let visited = push!(visited, rules)
        any(rule -> any(inserted -> refers_to_local(inserted, rules.scope, name, visited), rule.inserted),
            rules.rules)
      end
  end

uses_local(def::JiLSymbolMacro, name, visited) =
  !(def in visited) &&
  let visited = push!(visited, def)
    any(alias -> refers_to_local(alias.name, alias.scope, name, visited), Base.values(def.aliases))
  end

refers_to_local(inserted, scope, name, visited) =
  let meaning = resolved(inserted, scope)
    (meaning.name === name && may_be_local(name, meaning.scope)) ||
      uses_local(get_binding(meaning.name, meaning.scope), name, visited)
  end

# The names that are not replaced by aliases, because the compiler, or the macros of JiL, only
# recognize them by their name.
const syntactic_names =
  Set{Symbol}([:_, :., :..., :kw, :parameters, :else, :(=>), :quasiquote, :unquote, :var"unquote-splicing",
               :var"syntax-rules", :call_next_method])

is_syntactic(name) =
  name in syntactic_names || startswith(String(name), ':') # e.g., :: or :initform

# The elements of a list, which might have a dot, or of a vector, and what is after the last one.
decompose(form::Vector) = (collect(Any, form), nil)
decompose(form) =
  let elements = Any[] # A loop, because the lists might be long
    while has_elements(form)
      push!(elements, head(form))
      form = unsourced(tail(form))
    end
    elements, form
  end

has_elements(form) = false
has_elements(form::Union{Cons, Sourced, Pair}) = true

const Compound = Union{Cons, Sourced, Pair, Vector}

# Definition

syntax_rules(form, scope) =
  let (elements, rest) = decompose(form)
    rest isa Nil && !isempty(elements) && elements[1] isa Symbol &&
      base_name(elements[1], scope) === :var"syntax-rules" ||
      syntax_error("The definition of a macro must be a syntax-rules, but got $form")
    let has_ellipsis = length(elements) > 1 && elements[2] isa Symbol,
        (ellipsis, args) = has_ellipsis ? (elements[2], elements[3:end]) : (:..., elements[2:end])
      isempty(args) && syntax_error("syntax-rules requires a list of literals")
      let literals = checked_literals(args[1]),
          # A literal is not special, even when it is the ellipsis
          ellipsis = ellipsis in literals ? nothing : ellipsis
        SyntaxRules(ellipsis, literals, [syntax_rule(rule, ellipsis, literals) for rule in args[2:end]], scope)
      end
    end
  end

checked_literals(form) =
  let (literals, rest) = decompose(form)
    rest isa Nil && all(literal -> literal isa Symbol, literals) ||
      syntax_error("The literals of syntax-rules must be a list of names, but got $form")
    collect(Symbol, literals)
  end

syntax_rule(rule, ellipsis, literals) =
  with_loc(sourced_loc(rule)) do
    let (elements, rest) = decompose(rule)
      length(elements) == 2 && rest isa Nil ||
        syntax_error("A rule must have a pattern and a template, but got $rule")
      let (pattern, template) = elements
        pattern isa Compound && !(pattern isa Vector) && head(pattern) isa Symbol ||
          syntax_error("The pattern $pattern is not a list that starts with the name of the macro")
        let pattern = strip_sourced(tail(pattern)),
            template = strip_sourced(template),
            depths = pattern_depths(pattern, ellipsis, literals),
            analysed = with_repeated_names(parsed(template, ellipsis), depths)
          SyntaxRule(pattern, template, analysed, inserted_names(analysed, keys(depths), ellipsis))
        end
      end
    end
  end

# The variables of the pattern and the number of ellipses that apply to each one.
pattern_depths(pattern, ellipsis, literals) =
  let depths = Dict{Symbol, Int}()
    collect_depths!(depths, pattern, 0, ellipsis, literals)
    depths
  end

collect_depths!(depths, pattern, depth, ellipsis, literals) = nothing
collect_depths!(depths, pattern::Symbol, depth, ellipsis, literals) =
  if pattern === ellipsis
    syntax_error("The ellipsis is not after another pattern")
  elseif !(pattern in literals || pattern === :_)
    haskey(depths, pattern) && syntax_error("The variable $pattern occurs more than once in the pattern")
    depths[pattern] = depth
  end
collect_depths!(depths, pattern::Compound, depth, ellipsis, literals) =
  let (elements, rest) = decompose(pattern),
      index = findfirst(is_ellipsis(ellipsis), elements)
    count(is_ellipsis(ellipsis), elements) > 1 && syntax_error("The pattern $pattern has more than one ellipsis")
    index == 1 && syntax_error("The ellipsis is not after another pattern")
    for (i, element) in enumerate(elements)
      i === index ||
        collect_depths!(depths, element, i + 1 === index ? depth + 1 : depth, ellipsis, literals)
    end
    collect_depths!(depths, rest, depth, ellipsis, literals)
  end

is_ellipsis(ellipsis) = form -> form === ellipsis

#=
A template after the analysis of its ellipses: symbols and other atoms are themselves, vectors are
vectors of templates, and the others are these.
=#
struct ListTemplate
  elements::Vector{Any}
  rest::Any
end

struct Repetition # A template followed by an ellipsis
  template::Any
  names::Vector{Symbol} # The variables that it repeats
end

# As they were written, for the error messages
Base.show(io::IO, template::ListTemplate) = print(io, prepend(template.elements, template.rest))
Base.show(io::IO, repetition::Repetition) = print(io, repetition.template, " ...")

parsed(template, ellipsis) = template
parsed(template::Symbol, ellipsis) =
  template === ellipsis ? syntax_error("The ellipsis is not after another template") : template
parsed(template::Vector, ellipsis) = parsed_elements(template, ellipsis)
parsed(template::Union{Cons, Pair}, ellipsis) =
  let (elements, rest) = decompose(template)
    # In (... template), the ellipses of the template are not special
    length(elements) == 2 && rest isa Nil && elements[1] === ellipsis ?
      parsed(elements[2], nothing) :
      ListTemplate(parsed_elements(elements, ellipsis), parsed(rest, ellipsis))
  end

parsed_elements(elements, ellipsis) =
  foldl(elements; init=Any[]) do parts, element
    element === ellipsis && !isempty(parts) ?
      push!(parts, Repetition(pop!(parts), Symbol[])) :
      push!(parts, parsed(element, ellipsis))
  end

# The template where each ellipsis has the variables that it repeats. The depths are the number of
# ellipses that still have to be applied to each variable.
with_repeated_names(template, depths) = template
with_repeated_names(template::Symbol, depths) =
  get(depths, template, 0) > 0 ?
    syntax_error("The variable $template needs more ellipses in the template") :
    template
with_repeated_names(template::Vector, depths) = Any[with_repeated_names(element, depths) for element in template]
with_repeated_names(template::ListTemplate, depths) =
  ListTemplate(with_repeated_names(template.elements, depths), with_repeated_names(template.rest, depths))
with_repeated_names(repetition::Repetition, depths) =
  let names = repeated_names(repetition.template, depths)
    isempty(names) && syntax_error("There is nothing to repeat in the template $(repetition.template)")
    Repetition(with_repeated_names(repetition.template, inner_depths(depths, names)), names)
  end

inner_depths(depths, names) = merge(depths, Dict{Symbol, Int}(name => depths[name] - 1 for name in names))

#=
The variables that are repeated by an ellipsis after the template.

A variable might be inside more ellipses than in the pattern. As in SRFI 149, it is repeated by
the outermost ones. Thus, when the pattern is (_ (a b ...) ...), a is constant in the inner
repetition of (((a b) ...) ...). However, an inner ellipsis might not have anything else to
repeat. Thus, when the pattern is (_ (a ...) (b ...)), only a is repeated by the outer ellipsis
of ((a b ...) ...).
=#
repeated_names(template, depths) =
  let depth(name) = get(depths, name, 0),
      has_enough(group) = any(((name, n),) -> depth(name) >= n, group),
      reserved = Iterators.flatten(filter(!has_enough, inner_groups(template, 1)))
    setdiff(filter(name -> depth(name) > 0, template_names(template)), first.(reserved))
  end

subtemplates(template) = ()
subtemplates(template::Vector) = template
subtemplates(template::ListTemplate) = [template.elements; [template.rest]]

# The names inside each of the inner ellipses.
inner_groups(template, ellipses) =
  collect(Any, Iterators.flatmap(element -> inner_groups(element, ellipses), subtemplates(template)))
inner_groups(repetition::Repetition, ellipses) =
  [[occurrences(repetition, ellipses)]; inner_groups(repetition.template, ellipses + 1)]

# Each name in the template and the number of ellipses around it.
occurrences(template, ellipses) =
  collect(Tuple{Symbol, Int}, Iterators.flatmap(element -> occurrences(element, ellipses), subtemplates(template)))
occurrences(template::Symbol, ellipses) = [(template, ellipses)]
occurrences(repetition::Repetition, ellipses) = occurrences(repetition.template, ellipses + 1)

template_names(template) = unique(first.(occurrences(template, 0)))

inserted_names(template, variables, ellipsis) =
  filter(name -> !is_syntactic(name) && name !== ellipsis,
         setdiff(Set{Symbol}(template_names(template)), variables))

# Matching

# The forms that match a pattern followed by an ellipsis.
struct Repeated
  forms::Vector{Any}
end

# The forms that correspond to the variables of the pattern, or nothing when it does not match.
matches(pattern, form, rules, scope) = # numbers, strings, etc.
  typeof(pattern) === typeof(form) && isequal(pattern, form) ? Dict{Symbol, Any}() : nothing
matches(::Nil, ::Nil, rules, scope) = Dict{Symbol, Any}()
matches(pattern::Symbol, form, rules, scope) =
  pattern in rules.literals ?
    (is_same_name(pattern, rules.scope, form, scope) ? Dict{Symbol, Any}() : nothing) :
  pattern === :_ ? Dict{Symbol, Any}() :
  Dict{Symbol, Any}(pattern => form)
matches(pattern::Vector, form::Vector, rules, scope) = elements_match(pattern, form, rules, scope)
matches(pattern::Union{Cons, Pair}, form::Union{List, Pair}, rules, scope) = elements_match(pattern, form, rules, scope)

elements_match(pattern, form, rules, scope) =
  let (patterns, pattern_rest) = decompose(pattern),
      (forms, form_rest) = decompose(form),
      index = findfirst(is_ellipsis(rules.ellipsis), patterns)
    isnothing(index) ?
      sequence_matches(patterns, pattern_rest, forms, form_rest, rules, scope) :
      repeated_matches(patterns, index, pattern_rest, forms, form_rest, rules, scope)
  end

# When there is a dot in the pattern, its variable matches all other forms.
sequence_matches(patterns, pattern_rest, forms, form_rest, rules, scope) =
  let n = length(patterns)
    length(forms) < n || (length(forms) > n && pattern_rest isa Nil) ?
      nothing :
      all_matches([patterns; [pattern_rest]], [forms[1:n]; [prepend(forms[n+1:end], form_rest)]], rules, scope)
  end

repeated_matches(patterns, index, pattern_rest, forms, form_rest, rules, scope) =
  let pattern = patterns[index-1],
      before = index - 2,
      after = length(patterns) - index,
      n = length(forms) - before - after
    n < 0 ?
      nothing :
      let repeated = [matches(pattern, form, rules, scope) for form in forms[before+1:before+n]],
          others = all_matches([patterns[1:before]; patterns[index+1:end]; [pattern_rest]],
                               [forms[1:before]; forms[before+n+1:end]; [form_rest]],
                               rules, scope)
        isnothing(others) || any(isnothing, repeated) ?
          nothing :
          merge(others,
                Dict{Symbol, Any}(name => Repeated([match[name] for match in repeated])
                                  for name in keys(pattern_depths(pattern, rules.ellipsis, rules.literals))))
      end
  end

all_matches(patterns, forms, rules, scope) =
  let results = [matches(pattern, form, rules, scope) for (pattern, form) in zip(patterns, forms)]
    any(isnothing, results) ? nothing : merge(Dict{Symbol, Any}(), results...)
  end

# Whether both names have the same meaning, e.g., the else of a macro and a variable else do not.
is_same_name(name1, scope1, name2, scope2) = false
is_same_name(name1, scope1, name2::Symbol, scope2) =
  let meaning1 = resolved(name1, scope1),
      meaning2 = resolved(name2, scope2)
    meaning1.name === meaning2.name &&
      local_owner(meaning1.name, meaning1.scope) === local_owner(meaning2.name, meaning2.scope)
  end

# The bindings where the name is defined, when it is not in a module.
local_owner(name, scope::Union{ModuleScope, JuliaScope}) = nothing
local_owner(name, scope) = local_owner(name, scope.parent)
local_owner(name, scope::Union{LocalScope, MacroScope}) =
  !haskey(scope.defs, name) ? local_owner(name, scope.parent) :
  scope.defs[name] === declared_global ? nothing :
  scope.defs

# Expansion

instantiate(template, match, aliases) = template
instantiate(template::Symbol, match, aliases) =
  get(() -> get(aliases, template, template), match, template)
instantiate(template::Vector, match, aliases) =
  vector_from(instantiated_elements(template, match, aliases))
instantiate(template::ListTemplate, match, aliases) =
  prepend(instantiated_elements(template.elements, match, aliases), instantiate(template.rest, match, aliases))

instantiated_elements(elements, match, aliases) =
  Any[form for element in elements for form in instantiations(element, match, aliases)]

instantiations(template, match, aliases) = (instantiate(template, match, aliases),)
instantiations(repetition::Repetition, match, aliases) =
  Iterators.flatmap(match -> instantiations(repetition.template, match, aliases), repetitions(match, repetition.names))

# The matches inside each repetition.
repetitions(match, names) =
  let forms = [match[name].forms for name in names]
    allequal(length, forms) ||
      syntax_error("The variables $(join(names, ", ")) have different numbers of forms")
    [merge(match, Dict{Symbol, Any}(zip(names, current))) for current in zip(forms...)]
  end

#=
A macro that uses itself endlessly would overflow the stack, which might corrupt the state of
Julia. The simplest macros only do it after more than 2000 levels. The ones with many nested
forms in the template might still overflow the stack before this limit.
=#
const max_nested_expansions = 1000

is_too_nested(scope) = nested_expansions(scope) >= max_nested_expansions

# The expansion of the macro call and the scope where it must be converted.
expand_syntax(syntax, args, scope) = begin
  is_too_nested(scope) &&
    syntax_error("The expansion of $(syntax.base) has more than $max_nested_expansions nested macro calls")
  for rule in syntax.rules.rules
    let match = matches(rule.pattern, args, syntax.rules, scope)
      isnothing(match) || return expansion(rule, match, syntax.rules, scope)
    end
  end
  syntax_error("No rule of the macro matches $(unaliased(cons(syntax.base, args), scope))")
end

expansion(rule, match, rules, scope) =
  let aliases = Dict{Symbol, Symbol}(name => gensym(name) for name in rule.inserted),
      form = instantiate(rule.parsed, match, aliases)
    form,
    AliasScope(scope,
               Dict{Symbol, Alias}(new => Alias(name, rules.scope) for (name, new) in aliases),
               nested_expansions(scope) + 1)
  end

#=
In a body, the macro calls are expanded before converting any form, because the forms that are
before a definition need to know it, e.g., when a function assigns a variable defined below. The
expansion is kept, because another one would not have the names that were announced.
=#
struct Expanded
  form::Any
  scope::Scope
  loc::LineNumberNode
  call::Cons # the form that was expanded, its scope, and what its operator meant
  call_scope::Scope
  meaning::Any
end

statement_loc(form::Expanded) = form.loc

# The previous forms might have defined the operator, e.g., with macro or with a macro that defines it.
tojulia(form::Expanded, scope) =
  with_loc(form.loc) do
    is_same_meaning(form.meaning, get_binding(form.call.head, form.call_scope)) ?
      with_load_error(() -> tojulia(form.form, form.scope), form.loc) :
      tojulia(form.call, form.call_scope)
  end

is_same_meaning(meaning, current) = true # let-syntax and letrec-syntax
is_same_meaning(meaning::JiLSyntax, current) = false
# The definition of a local macro is converted twice (see announce_syntax!)
is_same_meaning(meaning::JiLSyntax, current::JiLSyntax) =
  meaning === current || is_same_rules(meaning.rules, current.rules)

is_same_rules(rules1, rules2) =
  rules1.scope === rules2.scope &&
  rules1.ellipsis === rules2.ellipsis &&
  rules1.literals == rules2.literals &&
  isequal([list(rule.pattern, rule.template) for rule in rules1.rules],
          [list(rule.pattern, rule.template) for rule in rules2.rules])

expanded_forms(forms, scope) =
  let forms = collect(Any, forms)
    # The macro calls that are directly in a module are expanded by Julia after evaluating the
    # previous forms. A single form does not have others before it.
    scope isa ModuleScope || length(forms) < 2 ?
      forms :
      Any[expanded_form(form, scope) for form in forms]
  end

expanded_form(form, scope) = form
expanded_form(form::Sourced, scope) =
  let loc = sourced_loc(form)
    with_loc(() -> sourced(expanded_form(unsourced(form), scope), loc), loc)
  end
expanded_form(form::Cons, scope) =
  !has_expansion(form.head, scope) ? form :
  operator_name(form.head, scope) === :begin ?
    cons(form.head, list((expanded_form(form, scope) for form in form.tail)...)) :
    let expansion = expansion_or_nothing(form, scope)
      isnothing(expansion) ?
        form :
        let (new_form, new_scope) = expansion
          announce_definitions!((new_form,), new_scope)
          Expanded(expanded_form(new_form, new_scope), new_scope, current_loc[],
                   form, scope, get_binding(form.head, scope))
        end
    end

# An error is only reported when the form is converted, as the operator might have another meaning then.
# However, an endless macro must stop here, as its template might have many calls to expand.
expansion_or_nothing(form, scope) =
  try
    body_expansion(form.head, form.tail, scope)
  catch e
    e isa ErrorException && !is_too_nested(scope) ? nothing : rethrow()
  end

has_expansion(op, scope) = false
has_expansion(op::Symbol, scope) =
  let name = operator_name(op, scope)
    name in (:begin, :var"let-syntax", :var"letrec-syntax") ||
      (!(name in special_forms) || name in function_forms) && get_binding(op, scope) isa JiLSyntax
  end

# The form that replaces another one in a body and its scope.
body_expansion(op, args, scope) =
  let name = operator_name(op, scope)
    name === :var"let-syntax" ? let_syntax_body(args, scope) :
    name === :var"letrec-syntax" ? letrec_syntax_body(args, scope) :
    expand_syntax(get_binding(op, scope), args, scope)
  end

# Special forms

# In a body, a macro can be used by the forms that are before its definition.
announce_syntax!(form, scope) = nothing
announce_syntax!(form::Sourced, scope) =
  with_loc(() -> announce_syntax!(unsourced(form), scope), sourced_loc(form))
announce_syntax!(form::Cons, scope) =
  let op = operator_name(form.head, scope)
    op === :begin ? foreach(form -> announce_syntax!(form, scope), form.tail) :
    op === :var"define-syntax" ? tojulia(form, scope) :
    nothing
  end

tojulia(::Val{:var"define-syntax"}, args, scope) =
  let (name, forms...) = some_args(:var"define-syntax", args),
      (doc, specs) = doc_and_forms(forms, 1),
      (spec,) = checked_args(:var"define-syntax", specs, 1)
    check_redefinition(base_name(name, scope), scope)
    define_syntax!(macro_name!(name, scope), base_name(name, scope), doc, syntax_rules(spec, scope), scope)
    nothing
  end

define_syntax!(name, base, doc, rules, scope) =
  if is_global(scope)
    # As with all other macros, it is through a Julia macro that the other modules find it
    let mod = top_scope(scope).mod,
        uniquename = Symbol(base, gensym()), # as in julia_macro, so that stack traces show the name
        syntax = JiLSyntax(mod, Symbol("@", uniquename), base, rules),
        expansion = :($expand_toplevel_syntax($syntax, forms, __scope__, __source__))
      add_binding!(name, syntax, scope)
      lift_macro!(:(macro $uniquename(__scope__, forms...) esc($expansion) end), name, syntax.name, doc, scope)
    end
  else
    add_binding!(name, local_syntax(base, rules, scope), scope)
  end

local_syntax(base, rules, scope) = JiLSyntax(top_scope(scope).mod, base, base, rules)

expand_toplevel_syntax(syntax, forms, scope, loc) =
  with_loc(loc) do
    tojulia_toplevel(expand_syntax(syntax, list(forms...), scope)...)
  end

tojil_macrocall(syntax::JiLSyntax, args, scope::ModuleScope) =
  Expr(:macrocall, GlobalRef(syntax.mod, syntax.name), current_loc[], scope, args...)
tojil_macrocall(syntax::JiLSyntax, args, scope) =
  with_load_error(current_loc[]) do
    tojulia(expand_syntax(syntax, args, scope)...)
  end

#=
(let-syntax ((name (syntax-rules ...)) ...) body ...)

In letrec-syntax, the templates can also use the other macros. As in macrolet, the definitions
in the body go to the scope around it.
=#
tojulia(::Val{:var"let-syntax"}, args, scope) =
  tojulia(let_syntax_body(args, scope)...)
tojulia(::Val{:var"letrec-syntax"}, args, scope) =
  tojulia(letrec_syntax_body(args, scope)...)

# The form with the body and its scope.
let_syntax_body(args, scope) =
  let (binds, body...) = some_args(:var"let-syntax", args)
    list(:begin, body...), MacroScope(scope, syntax_bindings(:var"let-syntax", binds, scope))
  end
letrec_syntax_body(args, scope) =
  let (binds, body...) = some_args(:var"letrec-syntax", args),
      body_scope = MacroScope(scope, Dict{Symbol, Any}())
    for (name, syntax) in syntax_bindings(:var"letrec-syntax", binds, body_scope)
      body_scope.defs[name] = syntax
      push!(body_scope.syntaxes, syntax)
    end
    list(:begin, body...), body_scope
  end

syntax_bindings(op, binds, scope) =
  let (elements, rest) = decompose(binds)
    rest isa Nil || syntax_error("$op requires a list of macros, but got $binds")
    Dict{Symbol, Any}(syntax_binding(checked_binding(op, bind)..., scope) for bind in elements)
  end

some_args(op, args) = isempty(args) ? syntax_error("$op requires arguments") : args

checked_binding(op, bind) =
  let (elements, rest) = decompose(bind)
    length(elements) == 2 && rest isa Nil ||
      syntax_error("$op requires lists with the name of a macro and a syntax-rules, but got $bind")
    elements
  end

syntax_binding(name, spec, scope) = begin
  name isa Symbol || syntax_error("$name is not the name of a macro")
  let base = base_name(name, scope)
    check_redefinition(base, scope)
    name => local_syntax(base, syntax_rules(spec, scope), scope)
  end
end

# (syntax-error "message" form ...), usually as a template, reports a wrong use of a macro.
tojulia(::Val{:var"syntax-error"}, args, scope) =
  syntax_error(join([unaliased(arg, scope) for arg in some_args(:var"syntax-error", args)], " "))

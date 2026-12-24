# The representation of the instances. The fields are typed so that the low-level access is fast.
mutable struct Instance
  class::Union{Missing,Instance} # missing only while the first class is being created
  const applicable::Bool
  func::Any # might be replaced by any other function
  const slots::Vector{Any}
end
(inst::Instance)(@nospecialize(args...)) = getfield(inst, :func)(args...)

#We now make a radical move, that forbids the use of . for the low-level access to the instance representations
Base.getproperty(inst::Instance, sym::Symbol) = slot_ref(inst, sym)
Base.setproperty!(inst::Instance, sym::Symbol, val) = slot_set!(inst, sym, val)
Base.propertynames(inst::Instance, private::Bool=false) = Tuple(class_slots(class_of(inst)))

_instance_ref(o, f) = getfield(o, :slots)[f]
_instance_set!(o, f, n) = getfield(o, :slots)[f] = n
"""
    is_instance(o)

Return whether `o` is an instance of a class of the object system.
"""
is_instance(o) = o isa Instance
"""
    instance_class(o)

Return the class of the instance `o`. For any value, use [`class_of`](@ref).
"""
instance_class(o) = getfield(o, :class)::Instance
"""
    instance_slots(o)

Return the vector with the values of all slots of the instance `o`, in the order of [`class_slots`](@ref).
"""
instance_slots(o) = getfield(o, :slots)
set_instance_class_to_self!(c) = setfield!(c, :class, c)
set_instance_proc!(o, f) = 
  getfield(o, :applicable) ? 
    setfield!(o, :func, f) :
    error("Can't set procedure of instance.")

_allocate_instance(class, nfields) = 
  Instance(
    class,
    false,
    (args...)->error("An instance isn't a procedure -- can't apply it."),
    Vector{Any}(undef, nfields))

_allocate_callable(class, nfields) =
  Instance(
    class,
    true,
    (args...)->error("Tried to call an entity before its proc is set."),
    Vector{Any}(undef, nfields))

#=
%allocate-instance, %allocate-entity, %instance-ref, %instance-set!
and class-of are the normal interface, from the rest of the code, to
the low-level memory system.  One thing to take note of is that the
protocol does not allow the user to add low-level instance
representations.  I have never seen a way to make that work.

Note that this implementation of class-of assumes the name of a the
primitive classes that are set up later.
=#

"""
    class_of(x)

Return the class of `x`, which is [`Top`](@ref) for the values that do not belong to the object system.
"""
class_of(x) = Top
class_of(x::Instance) = instance_class(x)

"""
    depth_first_cpl(class)

Return the class followed by all its superclasses, depth first and with repetitions.

This is one of the ways of implementing [`compute_cpl`](@ref).
"""
depth_first_cpl(class) =
  [class, foldl(vcat, map(depth_first_cpl, class_direct_superclasses(class)), init=[])...]

"""
    flavors_cpl(class)

Return the class followed by its superclasses, depth first, keeping only the first occurrence of each one,
as in the Flavors system.
"""
flavors_cpl(class) = 
  let base_cpl = [Object, Top]
    vcat(unique(filter(!in(base_cpl), depth_first_cpl(class))), base_cpl)
  end

"""
    loops_cpl(class)

Return the class followed by its superclasses, depth first, keeping only the last occurrence of each one,
as in the Loops system.
"""
loops_cpl(class) = 
  let base_cpl = [Object, Top]
    vcat(reverse(unique(reverse(filter(!in(base_cpl), depth_first_cpl(class))))), base_cpl)
  end

"""
    breath_first_cpl(class)

Return the class followed by its superclasses, breadth first and without repetitions.
"""
breath_first_cpl(class) = 
  let loop(sups, so_far) =
    sups == [] ?
      reverse(so_far) : 
      loop([sups[2:end]..., class_direct_superclasses(sups[1])...], 
           sups[1] in so_far ? so_far : [sups[1], so_far...])
    loop(class_direct_superclasses(class), [class])
end

#=
The initializer of the slots that are declared without an initial value. It is a
known function, and not just any one that returns missing, because these slots
inherit the initial value that a superclass might provide.
=#
no_initform() = missing

#=
Now we can get down to business.  First, we initialize the braid.
For Bootstrapping, we define an early version of MAKE, which is used
until everything that the real one needs is available.
=#
const bootstrapping = Ref(true)

"""
    new(class; slot=value...)

Create an instance of the class, whose slots have the given values or else the ones of their initforms.

# Example
```julia
@defclass(Point, [], [x=0, y=0])
new(Point, x=1).x # 1
```
"""
new(class; initargs...) =
  bootstrapping[] ?
    bootstrap_new(class; initargs...) :
    let instance = allocate_instance(class)
      initialize(instance, initargs)
      instance
    end

bootstrap_new(class; initargs...) =
  if class === Class || class === Callable
    let new = _allocate_instance(class, length(the_slots_of_a_class)),
        dslots = get(initargs, :direct_slots, []),
        dinits = [no_initform for s in dslots]
      slot_set!(new, :name, get(initargs, :name, :anonymous_class))
      slot_set!(new, :direct_superclasses, get(initargs, :direct_superclasses, [])) # To support computing the CPL
      slot_set!(new, :cpl, breath_first_cpl(new))
      slot_set!(new, :direct_slots, dslots)
      slot_set!(new, :direct_initializers, dinits)
      let slots = inherited_slots(new)
        slot_set!(new, :slots, slots)
        slot_set!(new, :initializers, [no_initform for s in slots])
        slot_set!(new, :getters_and_setters, slot_table(slots, slot_getter_and_setter))
      end
      new
    end
  elseif class === GenericFunction
    let new = _allocate_callable(class, length(class_slots(class)))
      slot_set!(new, :name, get(initargs, :name, :anonymous_generic_function))
      slot_set!(new, :methods, [])
      new
    end
  elseif class === MultiMethod
    let new = _allocate_callable(class, length(class_slots(class)))
      slot_set!(new, :specializers, get(initargs, :specializers, []))
      slot_set!(new, :procedure, get(initargs, :procedure, missing))
      slot_set!(new, :role, get(initargs, :role, :primary))
      new
    end
  end

#=
These are the real versions of slot-ref and slot-set!.  Because of the
way the new slot access protocol works, with no generic call in line,
they can be defined up front like this.  Cool eh?
=#

"""
    slot_ref(object, slot_name)

Return the value of the slot of the object. The usual syntax is `object.slot_name`.
"""
slot_ref(object, slot_name) = 
  let info = lookup_slot_info(class_of(object), slot_name),
      getter = info[1]
    getter(object)
  end

"""
    slot_set!(object, slot_name, new_value)

Change the value of the slot of the object. The usual syntax is `object.slot_name = new_value`.
"""
slot_set!(object, slot_name, new_value) =
  let info = lookup_slot_info(class_of(object), slot_name),
      setter = info[2]
    setter(object, new_value)
  end

"""
    lookup_slot_info(class, slot_name)

Return the functions that read and change the slot in the instances of the class.

These were computed by [`compute_getter_and_setter`](@ref).
"""
lookup_slot_info(class, slot_name) = 
  let getters_and_setters = 
        (class === Class || class === Callable) ?
          getters_and_setters_for_class :
          slot_ref(class, :getters_and_setters),
      entry = get(getters_and_setters, slot_name, missing)
    ismissing(entry) ?
      error("No slot $slot_name in instances of $(describe(class))") :
      entry
  end

slot_getter_and_setter(idx) =
  ((o)->_instance_ref(o, idx), (o, n)->_instance_set!(o, idx, n))

slot_table(slots, getter_and_setter) =
  Dict{Symbol,Any}(slot=>getter_and_setter(i) for (i, slot) in enumerate(slots))

#=
Given that the early version of MAKE is allowed to call accessors on
class metaobjects, the definitions for them come here, before the
actual class definitions, which are coming up right afterwards.
=#

"""
    class_name(class)

Return the name of the class.
"""
class_name(class) = slot_ref(class, :name)
"""
    class_direct_slots(class)

Return the names of the slots that the definition of the class declares.
"""
class_direct_slots(class) = slot_ref(class, :direct_slots)
"""
    class_slots(class)

Return the names of all slots of the instances of the class, including the inherited ones.
"""
class_slots(class) = slot_ref(class, :slots)
"""
    class_direct_initializers(class)

Return the functions that compute the initial values of the [`class_direct_slots`](@ref).
"""
class_direct_initializers(class) = slot_ref(class, :direct_initializers)
"""
    class_initializers(class)

Return the functions that compute the initial values of the [`class_slots`](@ref).
"""
class_initializers(class) = slot_ref(class, :initializers)
"""
    class_direct_superclasses(class)

Return the superclasses that the definition of the class declares.
"""
class_direct_superclasses(class) = slot_ref(class, :direct_superclasses)
"""
    class_cpl(class)

Return the class precedence list: the class and all its superclasses, from the most specific to the least specific one.
"""
class_cpl(class) = slot_ref(class, :cpl)
"""
    generic_methods(generic)

Return the methods of the generic function.
"""
generic_methods(generic) = slot_ref(generic, :methods)
"""
    method_specializers(method)

Return the classes of the parameters of the method.
"""
method_specializers(method) = slot_ref(method, :specializers)
"""
    method_procedure(method)

Return the function that implements the method, whose first parameter is `call_next_method`.
"""
method_procedure(method) = slot_ref(method, :procedure)
"""
    method_role(method)

Return the role of the method: `:before`, `:primary` or `:after`.
"""
method_role(method) = slot_ref(method, :role)

"""
    is_instance_of(x, class)

Return whether the class of `x` is the given class or one of its subclasses.
"""
is_instance_of(arg, c) = c in class_cpl(class_of(arg))
is_class(x) = is_instance(x) && is_instance_of(x, Class)
is_generic(x) = is_instance(x) && is_instance_of(x, GenericFunction)

#=
The description of a value in error messages. It does not depend on print_object,
because the error might be that there is no applicable method for that function.
=#
describe(x) = repr(x)
describe(x::Instance) =
  let name = class_name(class_of(x))
    is_class(x) || is_generic(x) ?
      "<$name $(slot_ref(x, :name))>" :
      "<$name>"
  end

# A slot that is declared in several classes is just one slot.
inherited_slots(class) =
  unique(vcat(map(class_direct_slots, class_cpl(class))...))

# The initial value comes from the most specific class that provides one.
inherited_initializer(class, slot) =
  let inits = [init
               for c in class_cpl(class)
               for (s, init) in zip(class_direct_slots(c), class_direct_initializers(c))
               if s === slot && init !== no_initform]
    isempty(inits) ? no_initform : first(inits)
  end

#=
The next 7 clusters define the 6 initial classes.  It takes 7 to 6
because the first and fourth both contribute to Class.
=#

const the_slots_of_a_class = [
  :name,
  :direct_superclasses,              #(class ...)        
  :direct_slots,               #((name . options) ...)
  :direct_initializers,
  :cpl,                        #(class ...) 
  :slots,                      #((name . options) ...) 
  :initializers,               #(proc ...)
  :getters_and_setters]          #((slot-name getter setter) ...)

const getters_and_setters_for_class = slot_table(the_slots_of_a_class, slot_getter_and_setter)

"""
The class of all classes. A subclass can be the `metaclass` of other classes (see [`@defclass`](@ref)).
"""
const Class = _allocate_instance(missing, length(the_slots_of_a_class))
set_instance_class_to_self!(Class)


"""
The class of all values, including the ones that do not belong to the object system.
"""
const Top = new(Class, direct_superclasses=[], direct_slots=[], name=:Top)
"""
The class of all instances. It is a superclass of all classes except [`Top`](@ref).
"""
const Object = new(Class, direct_superclasses=[Top], direct_slots=[], name=:Object)

#=
This cluster, together with the first cluster above that defines
Class and sets its class, have the effect of:

Class = new(Class, direct_superclasses=[Object], direct_slots=[:direct_superclasses, ...])
=#
slot_set!(Class, :name, :Class)
slot_set!(Class, :direct_superclasses, [Object])
slot_set!(Class, :direct_slots, the_slots_of_a_class)
slot_set!(Class, :cpl, [Class, Object, Top])
slot_set!(Class, :slots, the_slots_of_a_class)
slot_set!(Class, :direct_initializers, [no_initform for s in the_slots_of_a_class])
slot_set!(Class, :initializers, [no_initform for s in the_slots_of_a_class])
slot_set!(Class, :getters_and_setters, getters_and_setters_for_class)

bootstrap_class(name, metaclass, supers, slots) =
  new(metaclass, direct_superclasses=supers, direct_slots=slots, name=name)

"""
The class of the classes of callable instances. See [`Callable`](@ref).
"""
const ProcedureClass = bootstrap_class(:ProcedureClass, Class, [Class], [:name])
"""
The class of the classes whose instances can be called, such as [`GenericFunction`](@ref).
"""
const Callable = bootstrap_class(:Callable, Class, [ProcedureClass], [:name])
"""
The class of the generic functions, whose slots are `name` and `methods`.
"""
const GenericFunction = bootstrap_class(:GenericFunction, Callable, [Object], [:name, :methods])
"""
The class of the methods, whose slots are `specializers`, `procedure`, `generic_function` and `role`.
"""
const MultiMethod = bootstrap_class(:MultiMethod, Callable, [Object], [:specializers, :procedure, :generic_function, :role])

#=
These are the convenient syntax we expose to the base-level user.
=#
"""
    new_class(name, direct_superclasses, direct_slots)

Create a class, without assigning it to a variable. The slots are symbols.
"""
new_class(name, direct_superclasses, direct_slots) = new(Class, direct_superclasses=direct_superclasses, direct_slots=direct_slots, name=name)
"""
    new_generic(name)

Create a generic function without methods, without assigning it to a variable.
"""
new_generic(name) = new(GenericFunction, name=name)
"""
    new_method(specializers, procedure, role=:primary)

Create a method that is not in a generic function yet (see [`add_method!`](@ref)).

The `procedure` receives `call_next_method` before the arguments. The parameters without a specializer
accept any value.

# Example
```julia
add_method!(area, new_method([Circle], (call_next_method, c) -> 3.14*c.radius^2))
```
"""
new_method(specializers, procedure, role=:primary) =
  new(MultiMethod, specializers=pad_specializers(specializers, procedure), procedure=procedure, role=role)

# Just like in @defmethod, parameters without a specializer accept anything.
# Optional and variadic parameters are left without specializers.
pad_specializers(specializers, procedure) =
  let ms = procedure_methods(procedure)
    length(ms) == 1 && !only(ms).isva ?
      # nargs also counts the function itself and call_next_method
      pad_with_top(specializers, only(ms).nargs - 2) :
      [specializers...]
  end

pad_with_top(specializers, n) =
  [specializers..., fill(Top, max(0, n - length(specializers)))...]

# The function methods cannot be called from a generated function, where there is no latest world,
# but a generic function might be.
procedure_methods(procedure) =
  in_generated_function() ?
    [m.method for m in Base._methods_by_ftype(Tuple{typeof(procedure),Vararg{Any}}, -1, Base.tls_world_age())] :
    methods(procedure)

# The largest number of arguments that the method accepts, not counting call_next_method.
max_arguments(method) =
  maximum(m -> m.isva ? typemax(Int) : m.nargs - 2, procedure_methods(method_procedure(method)), init=0)

#=
The initialization protocol
=#
"""
    initialize(instance, initargs)

Give the slots of a new instance the values of the arguments of [`new`](@ref).

Methods for other classes should start with `call_next_method()`.
"""
const initialize = new_generic(:initialize)

#=
The instance structure protocol.
=#
"""
    allocate_instance(class)

Create an instance of the class whose slots have the values of their initforms.

This is the first step of [`new`](@ref). The other is [`initialize`](@ref).
"""
const allocate_instance = new_generic(:allocate_instance)
"""
    compute_getter_and_setter(class, slot, index)

Compute the functions that read and change the slot in the instances of the class.

The value of the slot is in the [`instance_slots`](@ref) at the index. The functions are called with the
instance and, to change the slot, the new value.
"""
const compute_getter_and_setter = new_generic(:compute_getter_and_setter)

#=
The class initialization protocol.
=#
"""
    compute_cpl(class)

Compute the class precedence list of a new class. By default, it is the C3 linearization.
"""
const compute_cpl = new_generic(:compute_cpl)
"""
    compute_slots(class)

Compute the names of all slots of the instances of a new class, including the inherited ones.
"""
const compute_slots = new_generic(:compute_slots)
"""
    compute_initializers(class)

Compute the functions that give the initial value of each slot of a new class.
"""
const compute_initializers = new_generic(:compute_initializers)

#=
The generic invocation protocol.
=#
"""
    compute_apply_generic(generic)

Compute the function that is called when the generic function is called.
"""
const compute_apply_generic = new_generic(:compute_apply_generic)
"""
    compute_methods(generic)

Compute the function that, given a tuple of arguments, returns the applicable methods, starting with the
most specific one.
"""
const compute_methods = new_generic(:compute_methods)
"""
    compute_is_method_more_specific(generic)

Compute the function that, given two methods and a tuple of arguments, returns whether the first method
is more specific than the second one.
"""
const compute_is_method_more_specific = new_generic(:compute_is_method_more_specific)
"""
    compute_apply_methods(generic)

Compute the function that, given the applicable methods and a tuple of arguments, calls the methods.
"""
const compute_apply_methods = new_generic(:compute_apply_methods)

const no_applicable_method = new_generic(:no_applicable_method)

"""
    add_method!(generic, method)

Add the method to the generic function, replacing the one with the same role, classes and maximum number
of arguments, if there is one.
"""
add_method!(generic, method) = begin
  is_generic(generic) ||
    error("Cannot add a method to $(describe(generic)), as it is not a generic function.")
  register_pending_methods() # They are older than this one
  install_method!(generic, method)
  is_precompiling() && !is_loading_dependency() && save_method(generic, method)
  method
end

install_method!(generic, method) = begin
  slot_set!(method, :generic_function, generic)
  slot_set!(generic, :methods,
            [method, filter(m->!is_same_method(m, method), generic_methods(generic))...])
  isnothing(protocol_default(generic)) || Threads.atomic_add!(protocol_version, 1)
  set_instance_proc!(generic, compute_apply_generic(generic))
end

# A method replaces another one that is applicable to the same arguments.
is_same_method(m1, m2) =
  method_role(m1) === method_role(m2) &&
  method_specializers(m1) == method_specializers(m2) &&
  max_arguments(m1) == max_arguments(m2)

#=
Adding a method calls COMPUTE-APPLY-GENERIC, the result of which calls
the other generics in the generic invocation protocol.  Two, related,
problems come up.  A chicken and egg problem and a infinite regress
problem.

In order to add our first method to COMPUTE-APPLY-GENERIC, we need
something sitting there, so it can be called. Thus, the generics in the
invocation protocol start with their default behaviour, which is defined
by the following functions.

Then, the infinite regress is solved by special casing the invocation of
generics in the invocation protocol, which always have the default behaviour.
=#
default_apply_generic(generic) =
  let default = protocol_default(generic),
      dispatch = Dispatch(generic)
    (@nospecialize(args...)) ->
      !isnothing(default) && !isnothing(protocol_default(args[1])) ?
        default(args...) :
        dispatch(args)
  end

default_methods(generic) =
  MethodSelector(generic, compute_is_method_more_specific(generic))

default_is_method_more_specific(generic) = is_method_more_specific

default_apply_methods(generic) =
  (methods, args) -> isempty(methods) ? no_applicable_method(generic, args) : EffectiveMethod(methods)(args)

const protocol_defaults =
  [compute_apply_generic => default_apply_generic,
   compute_methods => default_methods,
   compute_is_method_more_specific => default_is_method_more_specific,
   compute_apply_methods => default_apply_methods]

protocol_default(generic) =
  let i = findfirst(((g, _),) -> g === generic, protocol_defaults)
    isnothing(i) ? nothing : protocol_defaults[i][2]
  end

# Each method that is added to the invocation protocol might change the behaviour of all generics.
const protocol_version = Threads.Atomic{Int}(0)

struct MethodSelector{F}
  generic::Instance
  is_more_specific::F
end

# The number of arguments also matters, hence the test with a dummy call_next_method.
(selector::MethodSelector)(args) =
  let ms = filter(method->length(method_specializers(method)) <= length(args) &&
                          applicable(method_procedure(method), () -> nothing, args...) &&
                          all(((a, s),)->is_instance_of(a, s), zip(args, method_specializers(method))),
                  generic_methods(selector.generic))
    sort(ms, lt=(m1, m2)->selector.is_more_specific(m1, m2, args))
  end

#=
The first specializers that are different decide. When there are none, the method
with more specializers is more specific and, then, the one that accepts fewer
arguments. The order between methods with different roles does not matter.
=#
is_method_more_specific(m1, m2, args) =
  let (s1, s2) = (method_specializers(m1), method_specializers(m2)),
      (p1, p2) = (pad_with_top(s1, length(s2)), pad_with_top(s2, length(s1))),
      (n1, n2) = (max_arguments(m1), max_arguments(m2)),
      i = findfirst(((c1, c2),) -> c1 !== c2, collect(zip(p1, p2)))
    !isnothing(i) ? ismore_specific(p1[i], p2[i], args[i]) :
    length(s1) != length(s2) ? length(s1) > length(s2) :
    n1 != n2 ? n1 < n2 :
    method_role(m1) !== method_role(m2) ? false :
    error("Two methods are equally specific.")
  end

ismore_specific(c1, c2, arg) = 
  let cpl = class_cpl(class_of(arg))
    findfirst(==(c1), cpl) <= findfirst(==(c2), cpl)
  end

#=
The procedures of the applicable methods, in the order in which they run: first the
before methods, then the most specific primary method, which might call the next ones,
and then the after methods, starting with the least specific one.
=#
struct EffectiveMethod
  before::Vector{Any}
  primary::Vector{Any}
  after::Vector{Any}
end

EffectiveMethod(methods) =
  let procedures(role) = Any[method_procedure(m) for m in methods if method_role(m) === role]
    isempty(procedures(:primary)) ?
      error("No applicable primary method for function $(slot_ref(slot_ref(first(methods), :generic_function), :name)).") :
      EffectiveMethod(procedures(:before), procedures(:primary), reverse(procedures(:after)))
  end

no_next_method() = error("No next method.")

(effective::EffectiveMethod)(args) =
  if isempty(effective.before) && isempty(effective.after)
    call_primary_method(effective.primary, 1, args)
  else
    foreach(procedure->procedure(no_next_method, args...), effective.before)
    let result = call_primary_method(effective.primary, 1, args)
      foreach(procedure->procedure(no_next_method, args...), effective.after)
      result
    end
  end

call_primary_method(procedures, i, args) =
  procedures[i](i == length(procedures) ? no_next_method : () -> call_primary_method(procedures, i + 1, args),
                args...)

#=
Computing the effective method takes much longer than calling it. Thus, each generic
remembers the ones it computed for the classes of the arguments. This is only valid
when nothing else matters, i.e., when the generic has the default behaviour and
the procedures do not depend on the Julia types of the arguments.

As a generic might be called from several threads, the tables are never modified:
they are replaced by others with an additional entry. In the worst case, an entry is lost.
Adding a method to the generic also creates a new Dispatch, hence without entries.
=#
# A persistent dictionary shares the previous entries instead of copying them for each new one
const EffectiveMethods = Base.PersistentDict{Any,EffectiveMethod}

struct DispatchTable
  version::Int # of the invocation protocol
  methods::Vector{Any} # a copy, because the slot of the generic might be changed directly
  valid::Bool
  effective_methods::EffectiveMethods
end

mutable struct Dispatch{F}
  const generic::Instance
  const methods_getter::F # calling generic_methods would take longer than the rest of the dispatch
  @atomic table::DispatchTable
end

Dispatch(generic) =
  Dispatch(generic, lookup_slot_info(class_of(generic), :methods)[1], DispatchTable(-1, [], false, EffectiveMethods()))

#=
The methods of a generic are the current ones even when the caller started before they were
defined, e.g., a task. Thus, they are selected, and called, in the latest world.
=#
(dispatch::Dispatch)(args) =
  in_latest_world() ? call_generic(dispatch, args) :
  # There is no latest world here, and the methods that are remembered might be too new
  in_generated_function() ? select_and_call(dispatch, current_table(dispatch), args) :
  Base.invokelatest(call_generic, dispatch, args)

in_generated_function() = Base.get_world_counter() == typemax(UInt)

in_latest_world() = Base.tls_world_age() == Base.get_world_counter()

call_generic(dispatch, args) =
  let table = current_table(dispatch),
      effective = table.valid ? get(table.effective_methods, map(class_of, args), nothing) : nothing
    isnothing(effective) ? select_and_call(dispatch, table, args) : effective(args)
  end

select_and_call(dispatch, table, args) =
  let generic = dispatch.generic,
      methods = compute_methods(generic)(args)
    isempty(methods) ? no_applicable_method(generic, args) :
    table.valid ? add_effective_method!(dispatch, table, map(class_of, args), EffectiveMethod(methods))(args) :
    compute_apply_methods(generic)(methods, args)
  end

# The tables use the identity of the classes, which is not preserved in precompiled packages.
# The world is tested again because another thread might have just defined a method.
can_remember() = !is_precompiling() && in_latest_world()

current_table(dispatch) =
  let table = @atomic(dispatch.table),
      methods = dispatch.methods_getter(dispatch.generic),
      version = protocol_version[]
    table.version == version && same_elements(table.methods, methods) ?
      table :
      let table = DispatchTable(version, copy(methods), has_default_behaviour(dispatch.generic), EffectiveMethods())
        can_remember() ? (@atomic dispatch.table = table) : table
      end
  end

same_elements(xs, ys) =
  length(xs) == length(ys) && all(i -> xs[i] === ys[i], eachindex(xs))

add_effective_method!(dispatch, table, key, effective) = begin
  can_remember() &&
    @atomic dispatch.table =
      DispatchTable(table.version, table.methods, true, EffectiveMethods(table.effective_methods, key=>effective))
  effective
end

# An extension of the protocol might not give always the same answer, so it is called every time.
has_default_behaviour(generic) =
  !any(is_protocol_extension(generic), generic_methods(compute_methods)) &&
  !any(is_protocol_extension(generic), generic_methods(compute_is_method_more_specific)) &&
  !any(is_protocol_extension(generic), generic_methods(compute_apply_methods)) &&
  all(accepts_any_type ∘ method_procedure, generic_methods(generic))

is_protocol_extension(generic) = method ->
  !any(default -> default === method, default_protocol_methods) &&
  all(c -> is_instance_of(generic, c), method_specializers(method))

# Only anonymous functions, because it is possible to add methods to the others.
accepts_any_type(procedure) = false
accepts_any_type(procedure::Function) =
  startswith(string(nameof(procedure)), '#') &&
  # The first parameters are the function itself and call_next_method
  all(m -> all(t -> t === Any || t === Vararg{Any}, Base.unwrap_unionall(m.sig).parameters[3:end]),
      procedure_methods(procedure))

#=
The next thing to do is bootstrap generic functions.
=# 
for (generic, default) in protocol_defaults
  set_instance_proc!(generic, default)
end

#=
Methods that are added, while a package is being precompiled, to a generic function that
belongs to another package (including this one) are not saved by Julia, because it only saves
the objects of the package itself. Thus, the package has a list of these methods, and they are
added again when it is loaded (see register_methods).
=#
const saved_methods_name = Symbol("#jos_methods")

is_precompiling() = ccall(:jl_generating_output, Cint, ()) != 0

# The function __init__ of a dependency runs again whenever the dependency is loaded, so its methods are
# not saved. The package that is being precompiled is also in the list of the ones being loaded.
is_loading_dependency() = length(Base.package_locks) > 1

is_saved_elsewhere(object) = ccall(:jl_object_in_image, UInt8, (Any,), object) != 0

save_method(generic, method) =
  is_saved_elsewhere(generic) &&
  let mod = Base.moduleroot(parentmodule(typeof(method_procedure(method))))
    is_saved_elsewhere(mod) ?
      @warn("A function of $mod added a method to $(describe(generic)) that will not exist after loading the package that is being precompiled. Call it in the function __init__ of the package.") :
      push!(saved_methods(mod), generic=>method)
  end

saved_methods(mod) =
  Base.invokelatest(isdefined, mod, saved_methods_name) ?
    Base.invokelatest(getglobal, mod, saved_methods_name) :
    Core.eval(mod, :(const $saved_methods_name = $(Any[])))

const registered_modules = Set{Module}()

"""
    register_methods(mod)

Add again the methods that the package `mod` and its dependencies defined, while they were being
precompiled, for the generic functions of other packages. This is automatic after loading the package,
but a package that needs these methods in its `__init__` function should start it with
`JiL.register_methods(@__MODULE__)`.
"""
register_methods(mod) = register_pending_methods()

# Julia only calls the package callbacks after loading a package and all its dependencies and extensions.
# Thus, the methods are added in the order in which the packages were loaded, and not in the order of
# the callbacks, so that newer methods replace older ones and not the other way around.
register_pending_methods() = foreach(register_module, Base.loaded_modules_array())

register_module(mod) =
  # A second registration would replace newer methods
  if !(mod in registered_modules) &&
     is_saved_elsewhere(mod) && # Not the package that is being precompiled
     Base.invokelatest(isdefined, mod, saved_methods_name)
    push!(registered_modules, mod)
    foreach(((generic, method),) -> install_method!(generic, method), saved_methods(mod))
  end

#=
The macros expand to calls to the following functions. Only what the user writes is
evaluated in the module of the user, so that the macros do not depend on the names that are
visible there.
=#
define_method(generic, specializers, procedure, role) =
  add_method!(generic, new(MultiMethod, specializers=specializers, procedure=procedure, role=role))

# The value of the global variable, when it was defined in the module itself.
own_global(mod, name) =
  owns_binding(mod, name) ? Base.invokelatest(getglobal, mod, name) : nothing

#=
The generic function that a definition should use, given the current value of its name, if
there is one. The name might be already defined but not as a generic function, e.g., in Base.
Without a value, it might still be a generic function of the module, because the assignment in
the expansion of @defmethod is to a local variable when it is inside a function or let.
=#
generic_to_extend(mod, name) =
  let value = Base.invokelatest(isdefined, mod, name) ? Base.invokelatest(getglobal, mod, name) : nothing
    is_generic(value) ? value : new_generic(name)
  end
generic_to_extend(mod, name, value) = new_generic(name)
generic_to_extend(mod, name, value::Instance) = value
generic_to_extend(mod, name, value::Function) =
  own_global(mod, name) === value ?
    error("$name is already a function, but not a generic function of the object system.") :
    new_generic(name)

# An explicit definition only reuses the generic functions of the module itself.
generic_to_define(mod, name) = new_generic(name)
generic_to_define(mod, name, value) =
  is_generic(value) && (own_global(mod, name) === value || !is_global_value(mod, name, value)) ?
    value :
    new_generic(name)

is_global_value(mod, name, value) =
  Base.invokelatest(isdefined, mod, name) && Base.invokelatest(getglobal, mod, name) === value

apply_to_binding(f, mod, name) =
  let symbol = QuoteNode(without_escape(name))
    :($(Expr(:isdefined, esc(name))) ? $f($mod, $symbol, $(esc(name))) : $f($mod, $symbol))
  end

# The name that a macro of the user escaped, e.g., :(@defclass($(esc(name)), [], []))
without_escape(name) = Meta.isexpr(name, :escape) ? without_escape(name.args[1]) : name

# The same expression with the escape moved to its parts, so that the macros can analyse the
# expressions that a macro of the user escaped, e.g., :(@defclass(A, [], $(esc(slots))))
open_escape(form) =
  Meta.isexpr(form, :escape) ?
    let inner = open_escape(form.args[1])
      inner isa Expr && inner.head !== :escape ? Expr(inner.head, map(esc, inner.args)...) : form
    end :
    form

# The body of a method sees call_next_method, even when it is the body that is escaped.
escaped_like(form, name) = name
escaped_like(form::Expr, name) =
  let forms = filter(arg -> !(arg isa LineNumberNode), form.args)
    form.head === :escape ? esc(escaped_like(form.args[1], name)) :
    form.head === :block && length(forms) == 1 ? escaped_like(forms[1], name) :
    name
  end

# But a macro of the user might also escape only some parts of the body, e.g., :(println(1); $(esc(body)))
with_next_method(body, next) =
  let names = filter(!=(next), escaped_names(body, :call_next_method))
    isempty(names) ? body : Expr(:let, Expr(:block, [:($name = $next) for name in names]...), body)
  end

# The occurrences of the name in the form, with the escapes that surround each one
escaped_names(form, name) = form === name ? [name] : []
escaped_names(form::Expr, name) =
  let names = unique(reduce(vcat, [escaped_names(arg, name) for arg in form.args], init=[]))
    form.head === :escape ? map(esc, names) : names
  end

check_combination(comb) =
  without_escape(comb) === :standard || error("The method combination $comb is not supported.")

"""
    @generic_function name

Return the generic function that the module already has with that name or a new one.

This is only used by the expansion of the JiL macro `defgeneric`.
"""
macro generic_function(name, comb=:standard)
  check_combination(comb)
  apply_to_binding(generic_to_define, __module__, plain_argument(name))
end

"""
    @defgeneric name(params...)

Define a generic function without methods. If the module already has a generic function with that
name, preserve it and its methods.
"""
macro defgeneric(form, comb=:standard)
  let name = plain_argument(open_escape(form).args[1])
    check_combination(comb)
    :($(esc(name)) = $(apply_to_binding(generic_to_define, __module__, name)))
  end
end

"""
    @defmethod [role] name(params...) = body

Add a method to the generic function `name`, creating it if needed. A parameter `p::C` only
accepts instances of the class `C`. The last parameters might be optional, `p=default`, and variadic,
`p...`, but these cannot have a class. The `role` is `before`, `primary` (the default), or `after`.
In a primary method, `call_next_method()` calls the next most specific one with the same arguments.
"""
macro defmethod(form)
  defmethod_expansion(__module__, :primary, form)
end

macro defmethod(role, form)
  defmethod_expansion(__module__, role, form)
end

const method_roles = (:before, :primary, :after)

defmethod_expansion(mod, role, form) =
  let role = without_escape(role),
      (signature, body) = method_definition(open_escape(form)),
      name = plain_argument(signature.args[1]),
      params = [method_parameter(without_escape(name), open_escape(p)) for p in signature.args[2:end]],
      # One specializer for each required parameter, so that each one is matched with its argument
      specializers = [specializer for (_, specializer) in params if !isnothing(specializer)],
      next = escaped_like(body, :call_next_method),
      procedure = :(($next, $(first.(params)...))->$(with_next_method(body, next))),
      # When the generic function already exists there is no assignment, because Julia would warn about it
      # inside the loops of a file
      exists = without_escape(name) isa Symbol && is_global_generic(mod, without_escape(name)),
      generic = exists ? existing_generic(mod, name) : esc(name),
      definition = :(define_method($generic, [$(specializers...)], $(esc(procedure)), $(QuoteNode(role))))
    role in method_roles ||
      error("Unknown role $role in the definition of a method of $(without_escape(name)): it must be before, primary, or after.")
    without_escape(name) isa Symbol && !exists ?
      quote
        $(extend_generic(mod, name))
        $definition
      end :
      definition # The function might be from another module, e.g., JiL.print_object
  end

method_definition(form) =
  Meta.isexpr(form, (:(=), :function), 2) && Meta.isexpr(open_escape(form.args[1]), :call) ?
    (open_escape(form.args[1]), form.args[2]) :
    error("Unsupported definition of a method: $(form isa Expr ? form.args[1] : form). It must be name(params...) = body, without a return type or where.")

# The name might not be visible in the module of the macro of the user that did not escape it.
existing_generic(mod, name) =
  :($(Expr(:isdefined, esc(name))) ? $(esc(name)) : $generic_to_extend($mod, $(QuoteNode(without_escape(name)))))

is_global_generic(mod, name) =
  Base.invokelatest(isdefined, mod, name) && is_generic(Base.invokelatest(getglobal, mod, name))

# The assignment only happens when needed because the name might be imported.
extend_generic(mod, name) =
  :($(Expr(:isdefined, esc(name))) && $is_instance($(esc(name))) ||
    ($(esc(name)) = $(apply_to_binding(generic_to_extend, mod, name))))

# The parameter of the procedure and its specializer. Optional and variadic parameters have none.
method_parameter(name, param) = (param, Top)
method_parameter(name, param::Expr) =
  without_escape(param) isa Symbol ? (param, Top) :
  Meta.isexpr(param, :(::), 2) && without_escape(param.args[1]) isa Symbol ? (param.args[1], esc(param.args[2])) :
  Meta.isexpr(param, :(...), 1) && without_escape(param.args[1]) isa Symbol ? (param, nothing) :
  Meta.isexpr(param, (:kw, :(=)), 2) && without_escape(param.args[1]) isa Symbol ? (Expr(:kw, param.args...), nothing) :
  Meta.isexpr(param, :parameters) ?
    error("Methods cannot have keyword parameters, but $name has.") :
    error("Unsupported parameter $(param.head in (:kw, :(=)) ? join(param.args, "=") : param) in the definition of a method of $name.")

const default_protocol_methods =
  [define_method(generic, [GenericFunction], (call_next_method, generic)->default(generic), :primary)
   for (generic, default) in protocol_defaults]

@defmethod no_applicable_method(generic::GenericFunction, args) =
  error("No applicable method for function $(generic.name) with arguments ($(join(map(describe, args), ", ")))")

@defmethod initialize(object::Object, initargs) =
  for (key, val) in initargs
    slot_set!(object, key, val)
  end

@defmethod initialize(class::Class, initargs) = begin
  call_next_method()
  # Any collection is accepted, e.g., the lists of JiL
  slot_set!(class, :direct_superclasses, [get(initargs, :direct_superclasses, [])...])
  let direct_slots = [get(initargs, :direct_slots, [])...]
    slot_set!(class, :direct_slots, direct_slots)
    slot_set!(class, :direct_initializers, [get(initargs, :direct_initializers, [no_initform for s in direct_slots])...])
    slot_set!(class, :cpl, compute_cpl(class))
    let slots = compute_slots(class)
      slot_set!(class, :slots, slots)
      slot_set!(class, :initializers, compute_initializers(class))
      slot_set!(class, :getters_and_setters, slot_table(slots, i->compute_getter_and_setter(class, slots[i], i)))
    end
  end
end

@defmethod initialize(generic::GenericFunction, initargs) = begin
  call_next_method()
  slot_set!(generic, :methods, [])
  set_instance_proc!(generic, (args...)->error("Has no methods."))
end

@defmethod initialize(method::MultiMethod, initargs) = begin
  call_next_method()
  let specializers = Any[get(initargs, :specializers, [])...],
      role = get(initargs, :role, :primary)
    for specializer in specializers
      is_class(specializer) ||
        error("A method cannot be specialized on $(describe(specializer)), as it is not a class of the object system.")
    end
    role in method_roles || error("Unknown method role $(describe(role)).")
    slot_set!(method, :specializers, specializers)
    slot_set!(method, :procedure, initargs[:procedure])
    slot_set!(method, :role, role)
  end
end

initialize_slots!(instance, class) =
  let slots = instance_slots(instance)
    for (i, init) in enumerate(class_initializers(class))
      slots[i] = init()
    end
    instance
  end

@defmethod allocate_instance(class::Class) =
  initialize_slots!(_allocate_instance(class, length(class_initializers(class))), class)

@defmethod allocate_instance(class::Callable) =
  initialize_slots!(_allocate_callable(class, length(class_initializers(class))), class)

#=
C3 linearization: repeatedly take the first class that does not have to come
after another one. Thus, a class precedes its superclasses and the order of the
superclasses in each class definition is preserved in all of its subclasses.
=#
c3_merge(class, cpls) =
  let cpls = filter(!isempty, cpls),
      i = findfirst(cpl -> !any(other -> cpl[1] in other[2:end], cpls), cpls)
    isempty(cpls) ?
      [] :
      isnothing(i) ?
        error("The superclasses of $(class_name(class)) have inconsistent precedences.") :
        let next = cpls[i][1]
          [next, c3_merge(class, [cpl[1] === next ? cpl[2:end] : cpl for cpl in cpls])...]
        end
  end

# Object and Top are always the last ones, even if the superclasses omit them.
@defmethod compute_cpl(class::Class) =
  let supers = class_direct_superclasses(class),
      specific(classes) = filter(c -> !(c === Object || c === Top), classes)
    [class, c3_merge(class, map(specific, [map(class_cpl, supers)..., unique(supers)]))..., Object, Top]
  end

@defmethod compute_slots(class::Class) =
  inherited_slots(class)

@defmethod compute_initializers(class::Class) =
  [inherited_initializer(class, slot) for slot in class_slots(class)]

@defmethod compute_getter_and_setter(class::Class, slot, idx) =
  slot_getter_and_setter(idx)

#=
Now everything works, both generic functions and classes, so we can
turn on the real MAKE.
=#
bootstrapping[] = false

"""
    print_object(object, io)

Print the object. To change how the instances of a class are printed, define a method for it.

# Example
```julia
@defmethod print_object(c::Circle, io) = print(io, "a circle")
```
"""
const print_object = new_generic(:print_object)
@defmethod print_object(top::Top, io) =
  print(io, "<>")
@defmethod print_object(class::Class, io) =
  print(io, "<$(class_name(class_of(class))) $(class_name(class))>")
@defmethod print_object(obj::Object, io) =
  print(io, "<$(class_name(class_of(obj))) $(string(objectid(obj), base=62))>")
@defmethod print_object(gf::GenericFunction, io) =
  print(io, "<$(class_name(class_of(gf))) $(slot_ref(gf, :name)) with $(length(slot_ref(gf, :methods))) methods>")
@defmethod print_object(m::MultiMethod, io) =
  print(io, "<$(class_name(class_of(m))) $(method_name(slot_ref(m, :generic_function)))($(join(map(string ∘ class_name, slot_ref(m, :specializers)), ", ")))>")

# The method might not belong to a generic function yet.
method_name(generic) = is_generic(generic) ? slot_ref(generic, :name) : ""

# Connect this to Julia's native show.
Base.show(io::IO, inst::Instance) = print_object(inst, io)

#=
A copy has the same class as the original. Classes and callable instances, e.g.,
generic functions, are not copied, because their identity matters.
=#
Base.deepcopy_internal(inst::Instance, copies::IdDict) =
  is_class(inst) || getfield(inst, :applicable) ?
    inst :
    get(copies, inst) do
      let slots = instance_slots(inst),
          copy = _allocate_instance(instance_class(inst), length(slots))
        copies[inst] = copy # Before copying the slots, because they might refer to the instance
        for i in filter(i -> isassigned(slots, i), eachindex(slots))
          _instance_set!(copy, i, Base.deepcopy_internal(slots[i], copies))
        end
        copy
      end
    end

#=
When a class is defined again with the same superclasses and slots, e.g., because its file was
evaluated again, it is still the same class, so that the methods and the instances that already
exist remain valid. Otherwise, it is another class.
=#
define_class(existing, name, metaclass, supers, slots, initializers) =
  let initargs = (direct_superclasses=supers, direct_slots=slots, direct_initializers=initializers, name=name)
    if is_instance(existing) && is_class(existing)
      if class_of(existing) === metaclass &&
         class_direct_superclasses(existing) == supers &&
         class_direct_slots(existing) == slots
        initialize(existing, pairs(initargs))
        Threads.atomic_add!(protocol_version, 1) # An extension of compute_cpl might give another order
        existing
      else
        @warn "The class $name was redefined. The methods, subclasses and instances of the previous class are not updated."
        new(metaclass; initargs...)
      end
    else
      new(metaclass; initargs...)
    end
  end

"""
    @defclass(name, [superclasses...], [slots...], [metaclass=Class])

Define a class. Each slot is `name`, `name=initform`, or `[name, options...]`, where the options are
`initform=expression`, `reader=function`, and `writer=function`. A slot without an initform inherits
the one of the superclasses or else it is `missing`.
"""
macro defclass(name, supers, slots, extra...)
  let symbol = without_escape(name),
      slots = map(slot_definition, open_escape(slots).args),
      supers = isempty(open_escape(supers).args) ? [Object] : map(esc, open_escape(supers).args),
      accessors = [accessor_expansion(__module__, name, slot, option)
                   for (slot, options) in slots for option in options if option.args[1] !== :initform]
    symbol isa Symbol || error("Invalid class name $symbol")
    quote
      global $(esc(name)) =
        define_class(own_global($__module__, $(QuoteNode(symbol))),
                     $(QuoteNode(symbol)),
                     $(metaclass_option(extra...)),
                     [$(supers...)],
                     Symbol[$(map(QuoteNode ∘ first, slots)...)],
                     [$(map(initializer_expansion ∘ last, slots)...)])
      $(accessors...)
      $(esc(name))
    end
  end
end

metaclass_option() = Class
metaclass_option(option) = parsed_metaclass_option(open_escape(option))
parsed_metaclass_option(option) =
  Meta.isexpr(option, (:(=), :kw), 2) && without_escape(option.args[1]) === :metaclass ?
    esc(option.args[2]) :
    error("Unknown class option $option")

const slot_options = (:initform, :reader, :writer)

# The name of the slot and its options, e.g., a=1 is the same as [a, initform=1]
slot_definition(slot) =
  let slot = open_escape(slot)
    Meta.isexpr(slot, :vect) ?
      slot_definition(open_escape(slot.args[1]), map(slot_option, slot.args[2:end])) :
      slot_definition(slot, [])
  end
slot_definition(slot, options) =
  Meta.isexpr(slot, :(=), 2) ?
    slot_definition(slot.args[1], [Expr(:(=), :initform, slot.args[2]), options...]) :
    let name = without_escape(plain_argument(slot))
      name isa Symbol || error("Invalid slot $slot")
      for option in options
        Meta.isexpr(option, :(=), 2) && option.args[1] in slot_options ||
          error("Unknown option $option of the slot $name")
      end
      (name, options)
    end

slot_option(option) =
  let option = open_escape(option)
    Meta.isexpr(option, :(=), 2) ? Expr(:(=), without_escape(option.args[1]), option.args[2]) : option
  end

initializer_expansion(options) =
  let i = findfirst(option -> option.args[1] === :initform, options)
    isnothing(i) ? no_initform : esc(:(()->$(options[i].args[2])))
  end

accessor_expansion(mod, class, slot, option) =
  let name = plain_argument(option.args[2])
    defmethod_expansion(mod, :primary,
      option.args[1] === :reader ?
        :($name(o::$class) = $slot_ref(o, $(QuoteNode(slot)))) :
        :($name(o::$class, v) = $slot_set!(o, $(QuoteNode(slot)), v)))
  end

export
  is_instance, instance_class, instance_slots,
  class_of,
  depth_first_cpl, flavors_cpl, loops_cpl, breath_first_cpl,
  slot_ref, slot_set!,
  lookup_slot_info, 
  class_name, 
  class_direct_slots, 
  class_slots, 
  class_direct_initializers, 
  class_initializers, 
  class_direct_superclasses, 
  class_cpl, 
  generic_methods, 
  method_specializers, 
  method_procedure, 
  method_role,
  Class, Top, Object, ProcedureClass,  Callable, GenericFunction, MultiMethod,
  new_class, new_generic, new_method, add_method!,
  compute_apply_generic,
  compute_methods,
  compute_is_method_more_specific,
  compute_apply_methods,
  is_instance_of,
  initialize,
  allocate_instance,
  compute_cpl,
  compute_slots,
  compute_initializers,
  compute_getter_and_setter,
  new,
  @generic_function, # Used by the expansion of the JiL macro defgeneric
  @defgeneric, 
  @defmethod, 
  @defclass,
  print_object

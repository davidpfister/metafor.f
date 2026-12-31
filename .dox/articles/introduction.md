# Introduction {#introduction}

## What metafor is

Fortran has no reflection. A program cannot ask for the name of an object's
type, list the components of a derived type, read a component whose name it
only knows at run time, or call a type-bound procedure by name. Serializers,
printers, comparison routines and bindings to scripting languages end up
written by hand, one type at a time, and fall out of date as the types change.

metafor adds reflection as a code-generation step. It reads the Fortran
sources of a program, works out what each module declares, and writes Fortran
code that describes the public derived types. The program then `use`s the
module `metafor` and asks questions about its objects at run time:

@code{.f90}
use metafor
use shapes, only: circle_t, dp
type(circle_t), target :: c
class(*), allocatable :: a

print *, type_name(c)                  ! circle_t
print *, field_names(c)                ! label center radius
call set(c, 'radius', 2.0_dp)
call invoke(c, 'move', 1.0_dp, 2.0_dp) ! call c%move(1.0_dp, 2.0_dp)
call evaluate(c, 'area', a)            ! a = c%area()
...
@endcode

The user's code is never modified. The generated code `use`s the user's
modules, and the user's code `use`s `metafor`.

## How it works

metafor runs in three stages:

1. **Front end.** A lexer (@ref group_lexer) and a recursive-descent parser
   (@ref group_parser) turn each free-form source file into a syntax tree
   (@ref group_ast). The front end is derived from
   [sfort](https://github.com/Beliavsky/sfort) and accepts Fortran 2023
   syntax. metafor only needs declarations, so it skips the executable
   statements of procedures.
2. **Semantic model.** The model builder (@ref group_model_builder) records
   what the trees declare in a semantic model (@ref group_model): modules and
   their USE statements, derived types with their components and bindings,
   procedures, generics and enumerations. It settles the accessibility of
   every entity and resolves names across files: the module each USE refers
   to, the parent of each extended type, and where each kind parameter such
   as `dp` comes from.
3. **Generator.** The generator (@ref group_generator) writes one submodule of
   `metafor` per reflected type, plus a `registry` submodule that lists them
   all. Compiled with the program, these submodules supply everything the
   runtime API (@ref group_runtime) knows about the program's types.

```
 sources ──► lexer ──► parser ──► syntax trees ──► model ──► generator
                                                                │
                      program ◄── use metafor ◄── src/generated/*.f90
```

The runtime module `metafor` is hand-written and stable. Only the generated
submodules change when the types change, and because they are submodules,
adding or changing a type recompiles only that type's file and the registry.

## What can be reflected

- **Types:** the public derived types of modules. Types with type parameters,
  and extensions of such types, are left out.
- **Fields:** the public components of a type, inherited ones first, in the
  order of a structure constructor. Every field can be read; most can also be
  set. A field cannot be set when it is a pointer, a polymorphic component, a
  procedure pointer or a coarray, or when it has a derived type the generated
  code cannot name.
- **Bindings:** the public type-bound procedures, inherited ones included,
  with overrides applied. A binding can be called by name when the generated
  code can match every dummy argument: up to eight arguments after the passed
  object, of intrinsic types whose kinds it can name, of public derived types,
  or `CLASS(*)`; of rank 0 to 7 or assumed rank. A generic binding is called
  through those of its specifics that qualify. Defined operators, defined
  assignment and defined I/O are listed but cannot be called.

## Limitations

- Only **free-form** source is supported. Fixed-form files (`.f`, `.for`)
  are not read.
- Preprocessor directives are skipped with a warning, and macros are not
  expanded. Run the preprocessor first on sources that depend on it.
- Expressions are kept as text and never evaluated. A kind such as `dp` is
  traced back to the module that declares it, so the generated code can
  import it, but its value is never computed.
- An object whose fields are read with `get` must be a `TARGET`, because the
  returned value points into it.

## Status

metafor is early work in progress. The front end, the semantic model, the
generator and the runtime API work and are tested end to end; integration
with build tools comes next. The API may still change.

Continue with @ref usage for a complete walk-through, or see the
@ref cheatsheet for a summary of the commands and procedures.

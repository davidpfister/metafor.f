# Cheatsheet {#cheatsheet}

## Commands

| Command                                  | Effect                                                    |
|------------------------------------------|-----------------------------------------------------------|
| `metafor -o DIR input...`                | Write the reflection code of the inputs to `DIR`          |
| `metafor --include 'm::*' input...`      | Reflect only matching types (repeatable)                  |
| `metafor --exclude 'm::t' input...`      | Leave matching types out                                  |
| `metafor --list input...`                | Print the types that would be reflected                   |
| `metafor --check -o DIR input...`        | Write nothing; exit 1 when `DIR` is out of date           |
| `metafor --quiet ...`                    | Print only errors                                         |
| `metafor-ast input...`                   | Print the syntax trees                                    |
| `metafor-ast --model input...`           | Print the semantic model                                  |
| `metafor-ast --full input...`            | Parse executable statements too                           |
| `metafor-ast --list input...`            | Print the files the inputs name                           |
| `metafor-ast --json input...`            | Print the syntax trees as JSON                            |
| `metafor-ast --dot input...`             | Print a class diagram of the types (Graphviz DOT)         |
| `metafor-ast --mermaid input...`         | Print a class diagram of the types (Mermaid)              |

An input is a source file, a folder (searched recursively for `.f90`, `.f95`,
`.f03`, `.f08`, `.f18` and `.f23` files, skipping hidden folders and
`build/`) or an `fpm.toml`. The default output folder is `generated`.

Patterns: `module::type`, with `*` for any characters and `?` for one. A
pattern without `::` matches the module name. Patterns compare in lower case.

## Runtime API

@code{.f90}
use metafor
...
@endcode

### Types

| Call                          | Returns                                                    |
|-------------------------------|------------------------------------------------------------|
| `type_name(obj)`              | `circle_t`, `real`, `integer`, ...; `''` if unknown        |
| `qualified_type_name(obj)`    | `shapes::circle_t`; `''` if not reflected                  |
| `is_registered(obj)`          | Whether the dynamic type is reflected                      |
| `extends_type(obj, name)`     | Whether the type is `name` or extends it                   |
| `registered_types()`          | Qualified names of every reflected type                    |
| `type_info(obj)`              | Pointer to its `type_descriptor`, or null                  |
| `find_type(name)`             | Descriptor for `type` or `module::type`, or null           |

### Fields

| Call                                | Effect                                               |
|-------------------------------------|------------------------------------------------------|
| `fields(obj)`                       | `field_info` array, inherited fields first           |
| `field_count(obj)`                  | Number of fields                                     |
| `field_names(obj)`                  | Field names                                          |
| `has_field(obj, name)`              | Whether the field exists                             |
| `v = get(obj, name [, stat])`       | `value_ref` pointing at the component (`obj` a TARGET) |
| `v = get(obj, i [, stat])`          | The same, by position                                |
| `call set(obj, name, value [, stat])` | Assign a value of the field's type, kind and rank  |
| `value_text(v)`                     | Short text: `2.5`, `<point_t>`, `real(3,2)`, ...     |

`value_ref`: `v%defined`, `v%rank`, and the pointer of that rank,
`v%scalar` or `v%r1` to `v%r7`, all `class(*)`.

`field_info`: `name`, `declaration`, `type_name`, `kind`, `owner`, `rank`,
`flags`.

### Bindings

| Call                                                | Effect                         |
|-----------------------------------------------------|--------------------------------|
| `bindings(obj)`                                     | `binding_info` array           |
| `binding_names(obj)`                                | Binding names                  |
| `call invoke(obj, name [, a1, ..., a8] [, stat=st])` | `call obj%name(a1, ...)`       |
| `call evaluate(obj, name, res [, a1, ..., a8] [, stat=st])` | `res = obj%name(a1, ...)` |

`binding_info`: `name`, `kind`, `callable`, `generic`, `min_args`,
`max_args`. The result variable `res` is `class(*), allocatable`, with the
rank of the result.

### Status codes

| Code                   | Meaning                                                  |
|------------------------|----------------------------------------------------------|
| `META_OK`              | Success                                                  |
| `META_UNKNOWN_TYPE`    | The object's type is not reflected                       |
| `META_UNKNOWN_FIELD`   | No such field                                            |
| `META_TYPE_MISMATCH`   | The value has another type, kind or rank                 |
| `META_NOT_SETTABLE`    | The field cannot be set                                  |
| `META_UNKNOWN_BINDING` | No such binding                                          |
| `META_NOT_CALLABLE`    | The binding cannot be called, or not this way            |
| `META_NOT_DEFINED`     | Unallocated or disassociated component                   |
| `META_BAD_ARGUMENTS`   | No specific matches the number, types, kinds or ranks    |
| `META_BAD_RESULT`      | The result variable has the wrong rank                   |

Without `stat`, a failure stops the program, except in `get`.

### Constants

| Constant                                   | Use                                  |
|--------------------------------------------|--------------------------------------|
| `FIELD_ALLOCATABLE`, `FIELD_POINTER`       | Bits of `field_info%flags`           |
| `FIELD_POLYMORPHIC`, `FIELD_SETTABLE`      |                                      |
| `FIELD_PROCEDURE`                          |                                      |
| `BINDING_SUBROUTINE`, `BINDING_FUNCTION`   | `binding_info%kind`                  |
| `MAX_ARGUMENTS`                            | Most arguments after the object (8)  |

## Recipes

Test a flag:

@code{.f90}
if (iand(f(i)%flags, FIELD_SETTABLE) /= 0) call set(obj, f(i)%name, x)
...
@endcode

Print every field:

@code{.f90}
f = fields(obj)
do i = 1, size(f)
    print '(a," = ",a)', f(i)%name, value_text(get(obj, i))
end do
...
@endcode

Call only what can be called:

@code{.f90}
b = bindings(obj)
do i = 1, size(b)
    if (b(i)%callable .and. b(i)%kind == BINDING_SUBROUTINE .and. b(i)%min_args == 0) &
        call invoke(obj, b(i)%name)
end do
...
@endcode

Read a value of a known type:

@code{.f90}
v = get(obj, 'radius')
select type (r => v%scalar)
type is (real(dp))
    print *, r
end select
...
@endcode

## Requirements and limits

- Free-form sources only; preprocessor macros are not expanded.
- Public types of modules, without type parameters.
- `get` needs the object to be a `TARGET`.
- Never pass a constant or an expression for an argument the binding
  defines; give `stat` by keyword.

# Querying the Model {#queries}

metafor reads Fortran sources into a semantic model: modules, derived types,
procedures and how they relate. The query language selects entities of that
model with a short string:

```txt
type[extends=shape_t][public=true]
```

This reads "every public type that extends `shape_t`". Queries are useful for
writing tools on top of the metafor library: code generators, checks of
coding rules, documentation extractors.

Queries work on **source code**, when a tool runs, and not on the objects of
a running program. To inspect an object at run time, use the runtime API
described in @ref usage. The `metafor` and `metafor-ast` commands do not
accept queries; they are called from Fortran, through the module
`metafor_model_query` (@ref group_model_query).

## A first query

The examples of this page use this module, saved in `src/shapes.f90`:

@code{.f90}
module shapes
    use, intrinsic :: iso_fortran_env, only: dp => real64
    implicit none
    private
    public :: shape_t, circle_t, ring_t, dp, unit_circle

    type, abstract :: shape_t
        real(dp) :: center(2) = 0
    contains
        procedure(area_iface), deferred :: area
        procedure :: move
    end type

    type, extends(shape_t) :: circle_t
        real(dp) :: radius = 1
    contains
        procedure :: area => circle_area
    end type

    type, extends(circle_t) :: ring_t
        real(dp) :: inner = 0.5_dp
    contains
        procedure :: area => ring_area
    end type

    type :: cache_t                         ! private
        integer :: hits = 0
    end type
    ! ... the abstract interface area_iface, the subroutine move, and the
    ! functions circle_area, ring_area (real) and unit_circle (circle_t)
end module
...
@endcode

A query needs a model. This program builds one from the sources in `src`,
then prints the public extensions of `shape_t`:

@code{.f90}
program list_types
    use metafor_base, only: recover, clear_diags, failing
    use metafor_ast, only: reset_nodes
    use metafor_parser, only: parse_file, spec_only
    use metafor_sources, only: path_list, collect_sources
    use metafor_model, only: model
    use metafor_model_builder, only: build_file, resolve_model
    use metafor_model_query, only: find
    implicit none

    type(model)                   :: m
    type(path_list)               :: files
    character(:), allocatable     :: msg
    integer, allocatable          :: ids(:)
    integer                       :: i, root, stat

    recover = .true.                   ! report syntax errors instead of stopping
    spec_only = .true.                 ! declarations are enough

    call collect_sources('src', files, stat, msg)
    if (stat /= 0) error stop msg
    do i = 1, files%n
        call clear_diags()
        root = parse_file(files%get(i))
        if (.not. failing) call build_file(m, root, files%get(i))
        call reset_nodes()
    end do
    call resolve_model(m)              ! links the names across files

    ids = find(m, 'type[extends=shape_t][public=true]')
    do i = 1, size(ids)
        print '(a)', m%qualified_name(ids(i))
    end do
end program
...
@endcode

It prints:

```txt
shapes::circle_t
shapes::ring_t
```

Call `resolve_model` once all the files are added and before the first query.
Until then the parents of the types are not linked, and `extends` does not
see past the direct parent.

## Syntax

A query is an entity kind followed by any number of filters:

```txt
entity[key=value][key=value]...
```

- The entity is `type`, `procedure` or `module`. Alone, it selects every
  entity of that kind.
- **All** the filters must hold. There is no "or" and no negation, except by
  giving `false` to a boolean key.
- The entity, the keys and the values compare without regard to case, as
  Fortran names do.
- Blanks around the entity, the keys, the values and the brackets are ignored.
- A value may be enclosed in single or double quotes. They are optional and
  change nothing for a name. A value cannot contain `]`, even in quotes.
- Values are compared whole: there are no wildcards, and `type[name=circle]`
  does not select `circle_t`.

These three queries are the same:

```txt
type[name=circle_t][public=true]
type[name='circle_t'][public=yes]
TYPE [ Name = "CIRCLE_T" ] [ public = .true. ]
```

## Filters

### type

| Key        | Selects the types                                                  |
|------------|--------------------------------------------------------------------|
| `name`     | with this name                                                     |
| `module`   | defined in this module, submodule or program                       |
| `parent`   | whose direct parent has this name                                  |
| `extends`  | with an ancestor of this name, at any depth; not the type itself   |
| `abstract` | that are `ABSTRACT` (`true`) or not (`false`)                      |
| `public`   | that are public (`true`) or private (`false`)                      |

With the module `shapes`:

| Query                                  | Result                          |
|----------------------------------------|---------------------------------|
| `type`                                 | `shape_t` `circle_t` `ring_t` `cache_t` |
| `type[parent=shape_t]`                 | `circle_t`                      |
| `type[extends=shape_t]`                | `circle_t` `ring_t`             |
| `type[abstract=true]`                  | `shape_t`                       |
| `type[abstract=false][public=true]`    | `circle_t` `ring_t`             |
| `type[public=false]`                   | `cache_t`                       |

`parent` and `extends` take the name a type has where it is defined. If a
module says `use shapes, only: base => shape_t` and then
`extends(base)`, query `shape_t`, not `base`. A type from a module outside
the model is known only by the name written in the source, so use that name.

A boolean is `true`, `.true.`, `yes` or `1`, or else `false`, `.false.`, `no`
or `0`. Any other value, such as a misspelt `type[public=ture]`, matches
nothing.

### procedure

| Key        | Selects the procedures                                             |
|------------|--------------------------------------------------------------------|
| `name`     | with this name                                                     |
| `module`   | defined in this module, submodule or program                       |
| `kind`     | that are a `function` or a `subroutine`                            |
| `result`   | that are functions with a result of this type                      |

For `result`, give the word `integer`, `real`, `complex`, `logical` or
`character`, or the name of a derived type. The kind and the length are not
part of it: `real` also selects `real(dp)` and `double precision` functions,
and `real(dp)` selects nothing. A derived type goes by the name it has where
it is defined, as for `parent` and `extends`, even if a `USE` statement renames
it.

With the module `shapes`:

| Query                                  | Result                          |
|----------------------------------------|---------------------------------|
| `procedure[kind=subroutine]`           | `move`                          |
| `procedure[result=real]`               | `area_iface` `circle_area` `ring_area` |
| `procedure[result=circle_t]`           | `unit_circle`                   |

Some points on what counts as a procedure:

- **Interface bodies** are included, which is why `area_iface` appears above.
- **Type-bound procedures** are found under the name of the procedure, not of
  the binding: `procedure[name=circle_area]`, not `procedure[name=area]`.
- A **separate module procedure** can be found twice: its interface, and its
  body in the submodule. A body written `module procedure name` has the kind
  and the result of its interface. If the interface is not in the model, the
  `kind` and `result` filters do not select the body.
- **Internal procedures** of a procedure and **external procedures** are not
  in the model. The internal procedures of a main program are.

### module

| Key        | Selects the program units                                          |
|------------|--------------------------------------------------------------------|
| `name`     | with this name                                                     |
| `kind`     | that are a `module`, a `submodule` or a `program`                  |

Without `kind`, `module` selects all three.

## Using the results

`find` returns indices into the model, in the order of the model. The entity
of the query tells which array they refer to:

| Entity      | Array        | Element                                        |
|-------------|--------------|------------------------------------------------|
| `type`      | `m%types`    | @ref metafor_model::derived_type "derived_type" |
| `procedure` | `m%procs`    | @ref metafor_model::subprogram "subprogram"    |
| `module`    | `m%modules`  | @ref metafor_model::program_unit "program_unit" |

From an index, the rest of the model is within reach. This lists the
functions that return a `circle_t`, with the place where each is defined:

@code{.f90}
ids = find(m, 'procedure[result=circle_t]')
do i = 1, size(ids)
    associate(p => m%procs(ids(i)))
        print '(a,":",i0,": ",a)', m%modules(p%module)%file, p%line, p%name
    end associate
end do
...
@endcode

When a query cannot express a condition, select with the filters it has and
test the rest in Fortran. For instance, the types that have no components of
their own:

@code{.f90}
ids = find(m, 'type[public=true]')
do i = 1, size(ids)
    if (m%types(ids(i))%n_comp == 0) print '(a)', m%qualified_name(ids(i))
end do
...
@endcode

## Shortcuts

The common queries have a function each, which takes the name as an argument:

| Function                             | Same as                                 |
|--------------------------------------|-----------------------------------------|
| `types(m)`                           | `find(m, 'type')`                       |
| `types_where_name(m, name)`          | `find(m, 'type[name=...]')`             |
| `types_extending(m, base)`           | `find(m, 'type[extends=...]')`          |
| `procedures_where_name(m, name)`     | `find(m, 'procedure[name=...]')`        |
| `procedures_where_result(m, type)`   | `find(m, 'procedure[result=...]')`      |
| `modules_where_name(m, name)`        | `find(m, 'module[name=...]')`           |

## Checking a query

`find` never reports an error: a query with a mistake returns an empty array,
just like a query that matches nothing. When queries come from a user or a
configuration file, parse them first with `query_from_string`, which returns
the entity and the filters:

@code{.f90}
use metafor_model_query, only: reflect_query, query_from_string
type(reflect_query) :: q

q = query_from_string(text)
select case (q%entity)
case ('type', 'procedure', 'module')
    ! well formed
case ('')
    print '(a)', 'malformed query: ' // text
case default
    print '(a)', 'unknown entity: ' // q%entity
end select
...
@endcode

| Mistake                 | Example                  | `q%entity`            |
|-------------------------|--------------------------|-----------------------|
| Missing bracket         | `type[name=circle_t`     | `''`                  |
| Filter without `=`      | `type[public]`           | `''`                  |
| Missing entity          | `[name=circle_t]`        | `''`                  |
| Unknown entity          | `types[name=circle_t]`   | `types`               |
| Unknown key             | `type[colour=red]`       | `type`: not detected  |
| Invalid value           | `type[public=ture]`      | `type`: not detected  |

An unknown key or an invalid value matches nothing. To detect them, compare
the `key` and the `value` of each element of `q%filters` with those listed
above.

See @ref group_model_query for the reference of the module, and
@ref group_model for the contents of the model.

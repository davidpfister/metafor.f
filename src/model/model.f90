! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_model Semantic model
!! The declarations of a program, which metafor generates code from.
!!
!! The model describes what the modules of a program declare: their USE
!! statements and access statements, derived types with their type
!! parameters, components and bindings, module variables, procedures with
!! their dummy arguments, generic interfaces and enumerations. Submodules
!! and main programs are kept too, with everything in them private.
!!
!! Features:
!! - one flat array per kind of entity in @ref metafor_model::model
!!   "model", with entities referring to each other by index;
!! - names resolved across files: the module a USE names, the parent type
!!   of an extension, the derived type of a declaration;
!! - queries on inheritance: ancestors, inherited components in structure
!!   constructor order, bindings with overrides applied;
!! - declarations written back as Fortran text (@ref
!!   metafor_model::decl_text "decl_text", @ref metafor_model::typespec_text
!!   "typespec_text").
!!
!! @par Design decisions
!! Every index is into an array of the model, and 0 means "none". The
!! children of an entity are contiguous, so a range gives them: the
!! components of type `t` are `vars(first_comp : first_comp + n_comp - 1)`.
!! Kind parameters, bounds and initializers stay Fortran text, since the
!! generated code only writes them back. The model does not depend on the
!! parser: @ref group_model_builder fills it from syntax trees, and other
!! front ends could do the same.
!!
!! @par Limitations
!! Expressions are not evaluated: a kind such as `dp` stays the name `dp`.
!! The arrays may move when an entity is added, so do not hold an
!! `associate` or a pointer on an entity across a `new_*` call.
!!
!! @section model_examples Examples
!!
!! 1. Build the model of a file and print the components of a type:
!! @code{.f90}
!!    type(model) :: m
!!    integer :: t, i
!!    integer, allocatable :: comps(:)
!!
!!    spec_only = .true.
!!    call build_file(m, parse_file('src/shapes.f90'), 'src/shapes.f90')
!!    call resolve_model(m)
!!    t = m%find_type('shapes', 'circle_t')
!!    comps = m%all_components(t)
!!    do i = 1, size(comps)
!!        print '(a)', decl_text(m%vars(comps(i)))   ! real(dp) :: radius = 1
!!    end do
!!    ...
!! @endcode
!!
!! 2. Walk the types of every module, with their parents:
!! @code{.f90}
!!    do md = 1, m%n_modules
!!        associate(u => m%modules(md))
!!            do t = u%first_type, u%first_type + u%n_type - 1
!!                if (m%types(t)%parent /= 0) then
!!                    print '(a," extends ",a)', m%qualified_name(t), &
!!                        m%qualified_name(m%types(t)%parent)
!!                end if
!!            end do
!!        end associate
!!    end do
!!    ...
!! @endcode
!!
!! 3. Add entities by hand (as a builder does):
!! @code{.f90}
!!    md = m%new_module()
!!    m%modules(md)%name = 'geometry'
!!    t = m%new_type()
!!    m%types(t)%name = 'point_t'
!!    m%types(t)%module = md
!!    m%modules(md)%first_type = t
!!    m%modules(md)%n_type = 1
!!    ...
!! @endcode
module metafor_model
    implicit none
    private

    ! Program units (program_unit%kind)
    !> Program unit kind: a module.
    !! @ingroup group_model
    integer, parameter, public :: UNIT_MODULE = 1, UNIT_SUBMODULE = 2, UNIT_PROGRAM = 3
    !> @var unit_submodule
    !! Program unit kind: a submodule.
    !! @ingroup group_model
    !> @var unit_program
    !! Program unit kind: a main program.
    !! @ingroup group_model

    ! Accessibility. After building, an entity's access is PUBLIC or PRIVATE;
    ! everything in a submodule or program is PRIVATE (not accessible by USE).
    !> Accessibility not given; replaced by PUBLIC or PRIVATE when the model is built.
    !! @ingroup group_model
    integer, parameter, public :: ACCESS_DEFAULT = 0, ACCESS_PUBLIC = 1, ACCESS_PRIVATE = 2
    !> @var access_public
    !! Accessibility PUBLIC: reachable by USE.
    !! @ingroup group_model
    !> @var access_private
    !! Accessibility PRIVATE; everything in a submodule or program is PRIVATE.
    !! @ingroup group_model

    ! Declared types (typespec%base)
    !> Declared type: none (implicitly typed, or no type).
    !! @ingroup group_model
    integer, parameter, public :: TS_NONE = 0, TS_INTEGER = 1, TS_REAL = 2, TS_COMPLEX = 3, &
            TS_LOGICAL = 4, TS_CHARACTER = 5, TS_TYPE = 6, TS_CLASS = 7, &
            TS_PROCEDURE = 8
    !> @var ts_integer
    !! Declared type INTEGER.
    !! @ingroup group_model
    !> @var ts_real
    !! Declared type REAL (DOUBLE PRECISION is REAL with a kind).
    !! @ingroup group_model
    !> @var ts_complex
    !! Declared type COMPLEX.
    !! @ingroup group_model
    !> @var ts_logical
    !! Declared type LOGICAL.
    !! @ingroup group_model
    !> @var ts_character
    !! Declared type CHARACTER.
    !! @ingroup group_model
    !> @var ts_type
    !! Declared type TYPE(t).
    !! @ingroup group_model
    !> @var ts_class
    !! Declared type CLASS(t).
    !! @ingroup group_model
    !> @var ts_procedure
    !! Declared type PROCEDURE(iface), a procedure pointer or dummy procedure.
    !! @ingroup group_model

    ! What owns a var or a USE
    !> Owner kind: a program unit (`modules`).
    !! @ingroup group_model
    integer, parameter, public :: OWNER_MODULE = 1, OWNER_TYPE = 2, OWNER_PROC = 3, OWNER_ENUM = 4
    !> @var owner_type
    !! Owner kind: a derived type (`types`).
    !! @ingroup group_model
    !> @var owner_proc
    !! Owner kind: a procedure (`procs`).
    !! @ingroup group_model
    !> @var owner_enum
    !! Owner kind: an enumeration (`enums`).
    !! @ingroup group_model

    ! What a var is
    !> Variable role: a module variable or named constant.
    !! @ingroup group_model
    integer, parameter, public :: ROLE_VARIABLE = 1, ROLE_COMPONENT = 2, ROLE_TYPE_PARAM = 3, &
            ROLE_DUMMY = 4, ROLE_RESULT = 5, ROLE_ENUMERATOR = 6
    !> @var role_component
    !! Variable role: a component of a derived type.
    !! @ingroup group_model
    !> @var role_type_param
    !! Variable role: a type parameter of a derived type.
    !! @ingroup group_model
    !> @var role_dummy
    !! Variable role: a dummy argument.
    !! @ingroup group_model
    !> @var role_result
    !! Variable role: a function result.
    !! @ingroup group_model
    !> @var role_enumerator
    !! Variable role: an enumerator.
    !! @ingroup group_model

    !> No INTENT.
    !! @ingroup group_model
    integer, parameter, public :: INTENT_NONE = 0, INTENT_IN = 1, INTENT_OUT = 2, INTENT_INOUT = 3
    !> @var intent_in
    !! INTENT(IN).
    !! @ingroup group_model
    !> @var intent_out
    !! INTENT(OUT).
    !! @ingroup group_model
    !> @var intent_inout
    !! INTENT(INOUT).
    !! @ingroup group_model

    ! Attribute bits (data_entity%attrs)
    !> Variable attribute PARAMETER.
    !! @ingroup group_model
    integer, parameter, public :: ATTR_PARAMETER = 1, ATTR_ALLOCATABLE = 2, ATTR_POINTER = 4, &
            ATTR_TARGET = 8, ATTR_OPTIONAL = 16, ATTR_SAVE = 32, &
            ATTR_PROTECTED = 64, ATTR_VALUE = 128, ATTR_VOLATILE = 256, &
            ATTR_ASYNCHRONOUS = 512, ATTR_CONTIGUOUS = 1024, ATTR_BIND_C = 2048, &
            ATTR_NOPASS = 4096, ATTR_PASS = 8192, ATTR_EXTERNAL = 16384, &
            ATTR_INTRINSIC = 32768, ATTR_KIND = 65536, ATTR_LEN = 131072
    !> @var attr_allocatable
    !! Variable attribute ALLOCATABLE.
    !! @ingroup group_model
    !> @var attr_pointer
    !! Variable attribute POINTER.
    !! @ingroup group_model
    !> @var attr_target
    !! Variable attribute TARGET.
    !! @ingroup group_model
    !> @var attr_optional
    !! Variable attribute OPTIONAL.
    !! @ingroup group_model
    !> @var attr_save
    !! Variable attribute SAVE.
    !! @ingroup group_model
    !> @var attr_protected
    !! Variable attribute PROTECTED.
    !! @ingroup group_model
    !> @var attr_value
    !! Variable attribute VALUE.
    !! @ingroup group_model
    !> @var attr_volatile
    !! Variable attribute VOLATILE.
    !! @ingroup group_model
    !> @var attr_asynchronous
    !! Variable attribute ASYNCHRONOUS.
    !! @ingroup group_model
    !> @var attr_contiguous
    !! Variable attribute CONTIGUOUS.
    !! @ingroup group_model
    !> @var attr_bind_c
    !! Variable attribute BIND(C).
    !! @ingroup group_model
    !> @var attr_nopass
    !! Variable attribute NOPASS.
    !! @ingroup group_model
    !> @var attr_pass
    !! Variable attribute PASS.
    !! @ingroup group_model
    !> @var attr_external
    !! Variable attribute EXTERNAL.
    !! @ingroup group_model
    !> @var attr_intrinsic
    !! Variable attribute INTRINSIC.
    !! @ingroup group_model
    !> @var attr_kind
    !! A KIND type parameter.
    !! @ingroup group_model
    !> @var attr_len
    !! A LEN type parameter.
    !! @ingroup group_model

    ! Derived type attribute bits (derived_type%attrs)
    !> Derived type attribute ABSTRACT.
    !! @ingroup group_model
    integer, parameter, public :: TYPEATTR_ABSTRACT = 1, TYPEATTR_BIND_C = 2, TYPEATTR_SEQUENCE = 4
    !> @var typeattr_bind_c
    !! Derived type attribute BIND(C).
    !! @ingroup group_model
    !> @var typeattr_sequence
    !! Derived type with a SEQUENCE statement.
    !! @ingroup group_model

    ! Type-bound procedures (binding%kind) and their attribute bits
    !> Binding kind: a specific type-bound procedure.
    !! @ingroup group_model
    integer, parameter, public :: BINDING_SPECIFIC = 1, BINDING_GENERIC = 2, BINDING_FINAL = 3
    !> @var binding_generic
    !! Binding kind: a GENERIC binding.
    !! @ingroup group_model
    !> @var binding_final
    !! Binding kind: a FINAL statement.
    !! @ingroup group_model

    !> Binding attribute DEFERRED.
    !! @ingroup group_model
    integer, parameter, public :: BATTR_DEFERRED = 1, BATTR_NOPASS = 2, BATTR_NON_OVERRIDABLE = 4
    !> @var battr_nopass
    !! Binding attribute NOPASS.
    !! @ingroup group_model
    !> @var battr_non_overridable
    !! Binding attribute NON_OVERRIDABLE.
    !! @ingroup group_model

    ! Procedures (subprogram%kind) and their prefix bits (subprogram%prefix)
    !> Procedure kind: a function.
    !! @ingroup group_model
    integer, parameter, public :: PROCKIND_FUNCTION = 1, PROCKIND_SUBROUTINE = 2, &
            PROCKIND_MODULE_PROCEDURE = 3
    !> @var prockind_subroutine
    !! Procedure kind: a subroutine.
    !! @ingroup group_model
    !> @var prockind_module_procedure
    !! Procedure kind: a separate module procedure body (MODULE PROCEDURE name).
    !! @ingroup group_model

    !> Procedure prefix PURE.
    !! @ingroup group_model
    integer, parameter, public :: PREFIX_PURE = 1, PREFIX_ELEMENTAL = 2, PREFIX_RECURSIVE = 4, &
            PREFIX_IMPURE = 8, PREFIX_MODULE = 16, PREFIX_SIMPLE = 32, &
            PREFIX_NON_RECURSIVE = 64
    !> @var prefix_elemental
    !! Procedure prefix ELEMENTAL.
    !! @ingroup group_model
    !> @var prefix_recursive
    !! Procedure prefix RECURSIVE.
    !! @ingroup group_model
    !> @var prefix_impure
    !! Procedure prefix IMPURE.
    !! @ingroup group_model
    !> @var prefix_module
    !! Procedure prefix MODULE.
    !! @ingroup group_model
    !> @var prefix_simple
    !! Procedure prefix SIMPLE.
    !! @ingroup group_model
    !> @var prefix_non_recursive
    !! Procedure prefix NON_RECURSIVE.
    !! @ingroup group_model

    public :: model, program_unit, use_statement, rename, access_statement, derived_type, data_entity, binding, subprogram, &
            generic_interface, enumeration, typespec, name_entry
    public :: append_name
    public :: typespec_text, decl_text, is_intrinsic_module

    !> A name, the element of the shared list of names of the model.
    !!
    !! The targets of bindings and generics are ranges of `model%names`.
    !!
    !! @section name_entry_examples Examples
    !! @code{.f90}
    !!    do k = b%first_target, b%first_target + b%n_target - 1
    !!        print '(a)', m%names(k)%s
    !!    end do
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: name_entry
        character(:), allocatable :: s !< The name.
    end type

    !> The type specification of a declaration.
    !!
    !! Its fields are:
    !! - `base`: the declared type (`TS_*`);
    !! - `name`: the derived type for `TS_TYPE` and `TS_CLASS` (`*` for
    !!   `TYPE(*)` and `CLASS(*)`), the interface for `TS_PROCEDURE` (`''` for
    !!   none);
    !! - `kind`, `len`: the kind and length parameters as text, `''` for the
    !!   default; `len` is `*` or `:` when assumed or deferred;
    !! - `params`: the type parameter values of a parameterized derived type,
    !!   as text;
    !! - `type_ref`: the derived type in `model%types` once resolved, or 0.
    !!
    !! @section typespec_examples Examples
    !! @code{.f90}
    !!    ! real(dp), allocatable :: x(:)
    !!    print '(a)', typespec_text(v%ts)      ! real(dp)
    !!    print '(a)', v%ts%kind                ! dp
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: typespec
        integer :: base = TS_NONE
        character(:), allocatable :: name, kind, len, params
        integer :: type_ref = 0
    end type

    !> A program unit: a module, a submodule or a main program.
    !!
    !! Its fields are:
    !! - `name`, `file`, `line`: the unit and where it starts;
    !! - `kind`: `UNIT_MODULE`, `UNIT_SUBMODULE` or `UNIT_PROGRAM`;
    !! - `parent`: for a submodule, its parent as written, `ancestor` or
    !!   `ancestor:parent`;
    !! - `default_access`: the default accessibility of the unit;
    !! - `first_*`, `n_*`: the ranges of its USE statements, access
    !!   statements, types, variables, procedures, generics and enumerations.
    !!
    !! @section program_unit_examples Examples
    !! @code{.f90}
    !!    md = m%find_module('shapes', UNIT_MODULE)
    !!    print '(a,": ",i0," types")', m%modules(md)%file, m%modules(md)%n_type
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: program_unit
        character(:), allocatable :: name, file, parent
        integer :: kind = UNIT_MODULE, line = 0, default_access = ACCESS_PUBLIC
        integer :: first_use = 0, n_use = 0, first_access = 0, n_access = 0
        integer :: first_type = 0, n_type = 0, first_var = 0, n_var = 0
        integer :: first_proc = 0, n_proc = 0, first_generic = 0, n_generic = 0
        integer :: first_enum = 0, n_enum = 0
    end type

    !> A USE statement of a program unit or procedure.
    !!
    !! Its fields are:
    !! - `name`: the module used;
    !! - `owner_kind`, `owner`: the unit (`OWNER_MODULE`) or procedure
    !!   (`OWNER_PROC`) holding the statement;
    !! - `module_ref`: the module once resolved, 0 for intrinsic modules and
    !!   modules outside the model;
    !! - `intrinsic`, `only`: whether the statement says INTRINSIC or ONLY;
    !! - `first_rename`, `n_rename`: its ONLY items and renames.
    !!
    !! @section use_statement_examples Examples
    !! @code{.f90}
    !!    ! use, intrinsic :: iso_fortran_env, only: dp => real64
    !!    associate(u => m%uses(k))
    !!        r = u%first_rename
    !!        print '(a," => ",a)', m%renames(r)%local, m%renames(r)%original   ! dp => real64
    !!    end associate
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: use_statement
        character(:), allocatable :: name
        integer :: owner_kind = OWNER_MODULE, owner = 0, module_ref = 0
        logical :: intrinsic = .false., only = .false.
        integer :: first_rename = 0, n_rename = 0
    end type

    !> An ONLY item or a rename of a USE statement: `local => original`.
    !!
    !! For an ONLY item that is not renamed, both names are equal.
    !!
    !! @section rename_examples Examples
    !! @code{.f90}
    !!    associate(r => m%renames(k))
    !!        if (r%local /= r%original) print '(a," renames ",a)', r%local, r%original
    !!    end associate
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: rename
        character(:), allocatable :: local, original !< The local and the original name.
    end type

    !> A name listed in a PUBLIC or PRIVATE statement.
    !!
    !! The builder applies these statements to the entities of the unit.
    !!
    !! @section access_statement_examples Examples
    !! @code{.f90}
    !!    ! public :: circle_t
    !!    associate(a => m%accesses(k))
    !!        print '(a,1x,l1)', a%name, a%access == ACCESS_PUBLIC   ! circle_t T
    !!    end associate
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: access_statement
        character(:), allocatable :: name !< The name.
        integer :: access = ACCESS_PUBLIC !< `ACCESS_PUBLIC` or `ACCESS_PRIVATE`.
    end type

    !> A derived type definition.
    !!
    !! Its fields are:
    !! - `name`, `module`, `line`: the type and where it is defined;
    !! - `parent_name`: the EXTENDS name as written, a local name that may
    !!   be a USE rename; `parent`: the parent type once resolved, or 0;
    !! - `attrs`: `TYPEATTR_*` bits; `access`: its accessibility;
    !! - `private_components`, `private_bindings`: whether a PRIVATE
    !!   statement makes the components or the bindings private by default;
    !! - `first_param`, `first_comp`, `first_binding` and their counts: its
    !!   type parameters and components (in `vars`) and bindings.
    !!
    !! @section derived_type_examples Examples
    !! @code{.f90}
    !!    t = m%find_type('shapes', 'circle_t')
    !!    if (iand(m%types(t)%attrs, TYPEATTR_ABSTRACT) /= 0) print '(a)', 'abstract'
    !!    print '(i0)', m%depth(t)             ! 1: circle_t extends shape_t
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: derived_type
        character(:), allocatable :: name, parent_name
        integer :: module = 0, line = 0, parent = 0, attrs = 0, access = ACCESS_DEFAULT
        logical :: private_components = .false., private_bindings = .false.
        integer :: first_param = 0, n_param = 0, first_comp = 0, n_comp = 0
        integer :: first_binding = 0, n_binding = 0
    end type

    !> A data entity: a variable, component, type parameter, dummy argument,
    !! function result or enumerator.
    !!
    !! Its fields are:
    !! - `name`, `line`, `ts`: the entity and its type;
    !! - `owner_kind`, `owner`: what declares it (`OWNER_*`); `role`: what it
    !!   is (`ROLE_*`);
    !! - `attrs`: `ATTR_*` bits; `intent`: `INTENT_*`; `access`: its
    !!   accessibility;
    !! - `rank`, `shape`: the rank and the bounds as written (rank -1 for an
    !!   assumed rank); `corank`, `coshape` likewise for a coarray;
    !! - `init`: the initializer as text, given with `=>` when `pointer_init`;
    !! - `pass`: the PASS argument of a procedure pointer component;
    !!   `bind_name`: the NAME= of BIND(C).
    !!
    !! @section data_entity_examples Examples
    !! @code{.f90}
    !!    v = m%types(t)%first_comp
    !!    print '(a)', decl_text(m%vars(v))     ! real(dp), allocatable :: x(:, :)
    !!    if (iand(m%vars(v)%attrs, ATTR_ALLOCATABLE) /= 0) print '(i0)', m%vars(v)%rank   ! 2
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: data_entity
        character(:), allocatable :: name, shape, coshape, init, pass, bind_name
        type(typespec) :: ts
        integer :: owner_kind = 0, owner = 0, role = 0, attrs = 0, intent = INTENT_NONE
        integer :: rank = 0, corank = 0, access = ACCESS_DEFAULT, line = 0
        logical :: pointer_init = .false.
    end type

    !> A type-bound procedure: a specific binding, a GENERIC binding or a
    !! FINAL statement.
    !!
    !! Its fields are:
    !! - `name`: the binding (`''` for FINAL); `kind`: `BINDING_*`;
    !! - `procedure`: for a specific binding, the procedure bound
    !!   (`name => procedure`); `interface`: for a DEFERRED one, its
    !!   interface;
    !! - `pass`: the PASS argument, if named; `attrs`: `BATTR_*` bits;
    !!   `access`: its accessibility;
    !! - `owner`, `line`: the type and where the binding is declared;
    !! - `first_target`, `n_target`: the specifics of a GENERIC or the
    !!   subroutines of a FINAL, in `model%names`.
    !!
    !! @section binding_examples Examples
    !! @code{.f90}
    !!    ids = m%all_bindings(t)
    !!    do i = 1, size(ids)
    !!        associate(b => m%bindings(ids(i)))
    !!            if (b%kind == BINDING_SPECIFIC) print '(a," => ",a)', b%name, b%procedure
    !!        end associate
    !!    end do
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: binding
        character(:), allocatable :: name, procedure, interface, pass
        integer :: owner = 0, kind = BINDING_SPECIFIC, attrs = 0, access = ACCESS_DEFAULT, line = 0
        integer :: first_target = 0, n_target = 0
    end type

    !> A procedure: a module procedure, a separate module procedure body or
    !! an interface body.
    !!
    !! Its fields are:
    !! - `name`, `module`, `line`: the procedure and where it is defined;
    !! - `kind`: `PROCKIND_*`; `prefix`: `PREFIX_*` bits;
    !! - `first_arg`, `n_arg`: its dummy arguments, in `vars`; `result`: the
    !!   function result in `vars`, or 0;
    !! - `first_use`, `n_use`: its own USE statements;
    !! - `interface`: in an interface block; `abstract`: in an ABSTRACT
    !!   INTERFACE; `generic`: the generic interface it belongs to, or `''`;
    !! - `bind_c`, `bind_name`: BIND(C) and its NAME=; `access`: its
    !!   accessibility.
    !!
    !! @section subprogram_examples Examples
    !! @code{.f90}
    !!    associate(p => m%procs(k))
    !!        do a = p%first_arg, p%first_arg + p%n_arg - 1
    !!            print '(a)', decl_text(m%vars(a))   ! real(dp), intent(in) :: x
    !!        end do
    !!    end associate
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: subprogram
        character(:), allocatable :: name, bind_name, generic
        integer :: module = 0, kind = PROCKIND_SUBROUTINE, prefix = 0, result = 0
        integer :: first_arg = 0, n_arg = 0, first_use = 0, n_use = 0
        integer :: access = ACCESS_DEFAULT, line = 0
        logical :: interface = .false., abstract = .false., bind_c = .false.
    end type

    !> A generic interface: an interface block with a name, or a GENERIC
    !! statement.
    !!
    !! `name` may be a plain name or `operator(+)`, `assignment(=)`,
    !! `read(formatted)` and the like. The specific procedures are
    !! `names(first_target : first_target + n_target - 1)`.
    !!
    !! @section generic_interface_examples Examples
    !! @code{.f90}
    !!    associate(g => m%generics(k))
    !!        print '(a,": ",i0," specifics")', g%name, g%n_target   ! area: 2 specifics
    !!    end associate
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: generic_interface
        character(:), allocatable :: name
        integer :: module = 0, access = ACCESS_DEFAULT, line = 0
        integer :: first_target = 0, n_target = 0
    end type

    !> An enumeration: a C enumeration (BIND(C), without a name) or a
    !! Fortran 2023 enumeration type.
    !!
    !! The enumerators are `vars(first_value : first_value + n_value - 1)`,
    !! with the role `ROLE_ENUMERATOR` and the value written in the source,
    !! if any, as `init`.
    !!
    !! @section enumeration_examples Examples
    !! @code{.f90}
    !!    associate(e => m%enums(k))
    !!        do v = e%first_value, e%first_value + e%n_value - 1
    !!            print '(a," = ",a)', m%vars(v)%name, m%vars(v)%init   ! red = 1
    !!        end do
    !!    end associate
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: enumeration
        character(:), allocatable :: name
        integer :: module = 0, access = ACCESS_DEFAULT, line = 0
        logical :: bind_c = .false.
        integer :: first_value = 0, n_value = 0
    end type

    !> The semantic model: every entity of the program, by kind.
    !!
    !! Each kind of entity has an array and a count: `modules(1:n_modules)`,
    !! `uses(1:n_uses)`, `renames`, `accesses`, `types`, `vars`, `bindings`,
    !! `procs`, `generics`, `enums` and `names`. Entities refer to each other
    !! by index into these arrays, 0 meaning none.
    !!
    !! The `new_*` methods add an empty entity and return its index; the
    !! query methods answer the questions code generation asks (find a type,
    !! walk the inheritance chain, list inherited components and bindings).
    !!
    !! @section model_type_examples Examples
    !! @code{.f90}
    !!    type(model) :: m
    !!
    !!    call build_file(m, parse_file('src/shapes.f90'), 'src/shapes.f90')
    !!    call resolve_model(m)
    !!    t = m%find_type('shapes', 'circle_t')
    !!    print '(a)', m%qualified_name(t)            ! shapes::circle_t
    !!    print '(l1)', m%extends_name(t, 'shape_t')   ! T
    !!    print '(i0)', size(m%public_components(t))
    !!    call m%clear()
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model
    type :: model
        type(program_unit), allocatable :: modules(:)
        type(use_statement), allocatable :: uses(:)
        type(rename), allocatable :: renames(:)
        type(access_statement), allocatable :: accesses(:)
        type(derived_type), allocatable :: types(:)
        type(data_entity), allocatable :: vars(:)
        type(binding), allocatable :: bindings(:)
        type(subprogram), allocatable :: procs(:)
        type(generic_interface), allocatable :: generics(:)
        type(enumeration), allocatable :: enums(:)
        type(name_entry), allocatable :: names(:)
        integer :: n_modules = 0, n_uses = 0, n_renames = 0, n_accesses = 0, n_types = 0, &
                n_vars = 0, n_bindings = 0, n_procs = 0, n_generics = 0, n_enums = 0, n_names = 0
    contains
        procedure :: new_module, new_use, new_rename, new_access, new_type, new_var, &
                new_binding, new_proc, new_generic, new_enum, new_name
        procedure :: clear
        procedure :: find_module, find_type, local_type, qualified_name
        procedure :: is_extension, extends_name, depth
        procedure :: all_components, all_bindings
        procedure :: is_public_type, public_components
    end type

contains

    ! ------------------------------------------------------------------
    ! Adding entities. Each returns the index of a new, empty entity; set
    ! its fields afterwards (never pass a component of the model's arrays
    ! to these functions: the arrays may move).
    ! ------------------------------------------------------------------

    !> Adds an empty program unit.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%modules`.
    !!
    !! @ingroup group_model
    integer function new_module(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(program_unit), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%modules)) allocate(m%modules(16))
        if (m%n_modules == size(m%modules)) then
            allocate(tmp(2 * size(m%modules)))
            do i = 1, m%n_modules
                tmp(i) = m%modules(i)
            end do
            call move_alloc(tmp, m%modules)
        end if
        m%n_modules = m%n_modules + 1
        id = m%n_modules
        m%modules(id) = program_unit(name='', file='', parent='')
    end function

    !> Adds an empty USE statement.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%uses`.
    !!
    !! @ingroup group_model
    integer function new_use(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(use_statement), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%uses)) allocate(m%uses(16))
        if (m%n_uses == size(m%uses)) then
            allocate(tmp(2 * size(m%uses)))
            do i = 1, m%n_uses
                tmp(i) = m%uses(i)
            end do
            call move_alloc(tmp, m%uses)
        end if
        m%n_uses = m%n_uses + 1
        id = m%n_uses
        m%uses(id) = use_statement(name='')
    end function

    !> Adds a rename or ONLY item.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @param[in] local
    !!   The local name.
    !! @param[in] original
    !!   The name in the module.
    !! @return The index of the new entity in `m%renames`.
    !!
    !! @ingroup group_model
    integer function new_rename(m, local, original) result(id)
        class(model), intent(inout)   :: m
        character(*), intent(in)      :: local, original
        !private
        type(rename), allocatable :: tmp(:)
        character(:), allocatable :: l, o
        integer :: i

        l = local
        o = original
        if (.not. allocated(m%renames)) allocate(m%renames(16))
        if (m%n_renames == size(m%renames)) then
            allocate(tmp(2 * size(m%renames)))
            do i = 1, m%n_renames
                tmp(i) = m%renames(i)
            end do
            call move_alloc(tmp, m%renames)
        end if
        m%n_renames = m%n_renames + 1
        id = m%n_renames
        m%renames(id) = rename(local=l, original=o)
    end function

    !> Adds a name of an access statement.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @param[in] name
    !!   The name.
    !! @param[in] access
    !!   `ACCESS_PUBLIC` or `ACCESS_PRIVATE`.
    !! @return The index of the new entity in `m%accesses`.
    !!
    !! @ingroup group_model
    integer function new_access(m, name, access) result(id)
        class(model), intent(inout)   :: m
        character(*), intent(in)      :: name
        integer, intent(in)           :: access
        !private
        type(access_statement), allocatable :: tmp(:)
        character(:), allocatable :: nm
        integer :: i, a

        nm = name
        a = access
        if (.not. allocated(m%accesses)) allocate(m%accesses(16))
        if (m%n_accesses == size(m%accesses)) then
            allocate(tmp(2 * size(m%accesses)))
            do i = 1, m%n_accesses
                tmp(i) = m%accesses(i)
            end do
            call move_alloc(tmp, m%accesses)
        end if
        m%n_accesses = m%n_accesses + 1
        id = m%n_accesses
        m%accesses(id) = access_statement(name=nm, access=a)
    end function

    !> Adds an empty derived type.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%types`.
    !!
    !! @ingroup group_model
    integer function new_type(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(derived_type), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%types)) allocate(m%types(16))
        if (m%n_types == size(m%types)) then
            allocate(tmp(2 * size(m%types)))
            do i = 1, m%n_types
                tmp(i) = m%types(i)
            end do
            call move_alloc(tmp, m%types)
        end if
        m%n_types = m%n_types + 1
        id = m%n_types
        m%types(id) = derived_type(name='', parent_name='')
    end function

    !> Adds an empty data entity.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%vars`.
    !!
    !! @ingroup group_model
    integer function new_var(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(data_entity), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%vars)) allocate(m%vars(64))
        if (m%n_vars == size(m%vars)) then
            allocate(tmp(2 * size(m%vars)))
            do i = 1, m%n_vars
                tmp(i) = m%vars(i)
            end do
            call move_alloc(tmp, m%vars)
        end if
        m%n_vars = m%n_vars + 1
        id = m%n_vars
        m%vars(id) = data_entity(name='', shape='', coshape='', init='', pass='', bind_name='', &
                ts=typespec(name='', kind='', len='', params=''))
    end function

    !> Adds an empty binding.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%bindings`.
    !!
    !! @ingroup group_model
    integer function new_binding(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(binding), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%bindings)) allocate(m%bindings(16))
        if (m%n_bindings == size(m%bindings)) then
            allocate(tmp(2 * size(m%bindings)))
            do i = 1, m%n_bindings
                tmp(i) = m%bindings(i)
            end do
            call move_alloc(tmp, m%bindings)
        end if
        m%n_bindings = m%n_bindings + 1
        id = m%n_bindings
        m%bindings(id) = binding(name='', procedure='', interface='', pass='')
    end function

    !> Adds an empty procedure.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%procs`.
    !!
    !! @ingroup group_model
    integer function new_proc(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(subprogram), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%procs)) allocate(m%procs(16))
        if (m%n_procs == size(m%procs)) then
            allocate(tmp(2 * size(m%procs)))
            do i = 1, m%n_procs
                tmp(i) = m%procs(i)
            end do
            call move_alloc(tmp, m%procs)
        end if
        m%n_procs = m%n_procs + 1
        id = m%n_procs
        m%procs(id) = subprogram(name='', bind_name='', generic='')
    end function

    !> Adds an empty generic interface.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%generics`.
    !!
    !! @ingroup group_model
    integer function new_generic(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(generic_interface), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%generics)) allocate(m%generics(16))
        if (m%n_generics == size(m%generics)) then
            allocate(tmp(2 * size(m%generics)))
            do i = 1, m%n_generics
                tmp(i) = m%generics(i)
            end do
            call move_alloc(tmp, m%generics)
        end if
        m%n_generics = m%n_generics + 1
        id = m%n_generics
        m%generics(id) = generic_interface(name='')
    end function

    !> Adds an empty enumeration.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @return The index of the new entity in `m%enums`.
    !!
    !! @ingroup group_model
    integer function new_enum(m) result(id)
        class(model), intent(inout) :: m
        !private
        type(enumeration), allocatable :: tmp(:)
        integer :: i

        if (.not. allocated(m%enums)) allocate(m%enums(16))
        if (m%n_enums == size(m%enums)) then
            allocate(tmp(2 * size(m%enums)))
            do i = 1, m%n_enums
                tmp(i) = m%enums(i)
            end do
            call move_alloc(tmp, m%enums)
        end if
        m%n_enums = m%n_enums + 1
        id = m%n_enums
        m%enums(id) = enumeration(name='')
    end function

    !> Adds a name to the shared list of names.
    !!
    !! The array grows by doubling when full, so references into it do not
    !! stay valid: set the fields of the new entity through its index
    !! afterwards, and do not pass a component of the model as an argument.
    !!
    !! @param[inout] m
    !!   The model.
    !! @param[in] s
    !!   The name.
    !! @return The index of the new entity in `m%names`.
    !!
    !! @ingroup group_model
    integer function new_name(m, s) result(id)
        class(model), intent(inout)   :: m
        character(*), intent(in)      :: s
        !private
        type(name_entry), allocatable :: tmp(:)
        character(:), allocatable :: v
        integer :: i

        v = s
        if (.not. allocated(m%names)) allocate(m%names(64))
        if (m%n_names == size(m%names)) then
            allocate(tmp(2 * size(m%names)))
            do i = 1, m%n_names
                tmp(i) = m%names(i)
            end do
            call move_alloc(tmp, m%names)
        end if
        m%n_names = m%n_names + 1
        id = m%n_names
        m%names(id) = name_entry(s=v)
    end function

    !> Removes every entity.
    !!
    !! The arrays are freed and every count is set to 0.
    !!
    !! @param[inout] m
    !!   The model.
    !!
    !! @ingroup group_model
    subroutine clear(m)
        class(model), intent(inout) :: m

        if (allocated(m%modules)) deallocate(m%modules)
        if (allocated(m%uses)) deallocate(m%uses)
        if (allocated(m%renames)) deallocate(m%renames)
        if (allocated(m%accesses)) deallocate(m%accesses)
        if (allocated(m%types)) deallocate(m%types)
        if (allocated(m%vars)) deallocate(m%vars)
        if (allocated(m%bindings)) deallocate(m%bindings)
        if (allocated(m%procs)) deallocate(m%procs)
        if (allocated(m%generics)) deallocate(m%generics)
        if (allocated(m%enums)) deallocate(m%enums)
        if (allocated(m%names)) deallocate(m%names)
        m%n_modules = 0
        m%n_uses = 0
        m%n_renames = 0
        m%n_accesses = 0
        m%n_types = 0
        m%n_vars = 0
        m%n_bindings = 0
        m%n_procs = 0
        m%n_generics = 0
        m%n_enums = 0
        m%n_names = 0
    end subroutine

    ! ------------------------------------------------------------------
    ! Queries
    ! ------------------------------------------------------------------

    !> Finds a program unit by name.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] name
    !!   The name of the unit, in lower case.
    !! @param[in] kind
    !!   The kind of unit (`UNIT_*`); any kind when absent or 0 (optional).
    !! @return The first unit with that name and kind, or 0 if none.
    !!
    !! @ingroup group_model
    integer function find_module(m, name, kind) result(id)
        class(model), intent(in)      :: m
        character(*), intent(in)      :: name
        integer, intent(in), optional :: kind
        !private
        integer :: k

        k = 0
        if (present(kind)) k = kind
        do id = 1, m%n_modules
            if (m%modules(id)%name == name .and. (k == 0 .or. m%modules(id)%kind == k)) return
        end do
        id = 0
    end function

    !> Finds a derived type by module and name.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] module_name
    !!   The module defining the type, in lower case.
    !! @param[in] type_name
    !!   The type, in lower case.
    !! @return The type, or 0 if none.
    !!
    !! @ingroup group_model
    integer function find_type(m, module_name, type_name) result(id)
        class(model), intent(in)   :: m
        character(*), intent(in)   :: module_name, type_name
        !private
        integer :: md

        id = 0
        md = m%find_module(module_name)
        if (md /= 0) id = m%local_type(md, type_name)
    end function

    !> Finds a derived type defined in a given unit.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] md
    !!   The unit; 0 or less finds nothing.
    !! @param[in] name
    !!   The type, in lower case.
    !! @return The type, or 0 if none.
    !!
    !! @ingroup group_model
    integer function local_type(m, md, name) result(id)
        class(model), intent(in)   :: m
        integer, intent(in)        :: md
        character(*), intent(in)   :: name
        !private
        integer :: i

        id = 0
        if (md <= 0) return
        do i = m%modules(md)%first_type, m%modules(md)%first_type + m%modules(md)%n_type - 1
            if (m%types(i)%name == name) then
                id = i
                return
            end if
        end do
    end function

    !> Returns the qualified name of a type.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type.
    !! @return `module::type`, such as `shapes::circle_t`.
    !!
    !! @ingroup group_model
    function qualified_name(m, t) result(s)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t
        character(:), allocatable  :: s

        s = m%modules(m%types(t)%module)%name // '::' // m%types(t)%name
    end function

    !> Tests whether a type is another type or extends it.
    !!
    !! Only resolved parents are followed.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type tested.
    !! @param[in] base
    !!   The possible ancestor.
    !! @return `.true.` when `t` is `base` or one of its extensions.
    !!
    !! @ingroup group_model
    logical function is_extension(m, t, base) result(yes)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t, base
        !private
        integer :: k, steps

        yes = .false.
        k = t
        do steps = 1, 64
            if (k <= 0) return
            if (k == base) then
                yes = .true.
                return
            end if
            k = m%types(k)%parent
        end do
    end function

    !> Tests whether a type or one of its ancestors has a given name.
    !!
    !! Unlike `is_extension`, this also sees an ancestor outside the model,
    !! by the EXTENDS name of the last resolved type.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type.
    !! @param[in] name
    !!   The name, in lower case.
    !! @return `.true.` when `t` or an ancestor is named `name`.
    !!
    !! @ingroup group_model
    logical function extends_name(m, t, name) result(yes)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t
        character(*), intent(in)   :: name
        !private
        integer :: k, steps

        yes = .false.
        k = t
        do steps = 1, 64
            if (k <= 0) return
            if (m%types(k)%name == name) then
                yes = .true.
                return
            end if
            if (m%types(k)%parent == 0 .and. m%types(k)%parent_name == name) then
                ! An ancestor outside the model.
                yes = .true.
                return
            end if
            k = m%types(k)%parent
        end do
    end function

    !> Returns the depth of a type in its inheritance chain.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type.
    !! @return The number of resolved ancestors; 0 for a type that extends
    !!   nothing.
    !!
    !! @ingroup group_model
    integer function depth(m, t) result(d)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t
        !private
        integer :: k

        d = 0
        k = m%types(t)%parent
        do while (k > 0 .and. d < 64)
            d = d + 1
            k = m%types(k)%parent
        end do
    end function

    !> Returns the components of a type, inherited ones included.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type.
    !! @return The components in `vars`, the ancestors' first: the order of
    !!   a structure constructor.
    !!
    !! @ingroup group_model
    function all_components(m, t) result(ids)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t
        integer, allocatable       :: ids(:)
        !private
        integer :: chain(0:64), n, k, i

        n = chain_of(m, t, chain)
        allocate(ids(0))
        do k = n, 0, -1
            associate(ty => m%types(chain(k)))
                ids = [ids, (i, i = ty%first_comp, ty%first_comp + ty%n_comp - 1)]
            end associate
        end do
    end function

    !> Returns the bindings of a type, inherited ones included.
    !!
    !! A specific binding replaces the inherited one of the same name, in
    !! its place. GENERIC bindings of the same name are all kept, since they
    !! extend the generic. FINAL statements are not inherited.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type.
    !! @return The bindings in `bindings`, the ancestors' first.
    !!
    !! @ingroup group_model
    function all_bindings(m, t) result(ids)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t
        integer, allocatable       :: ids(:)
        !private
        integer :: chain(0:64), n, k, i, j
        logical :: replaced

        n = chain_of(m, t, chain)
        allocate(ids(0))
        do k = n, 0, -1
            associate(ty => m%types(chain(k)))
                do i = ty%first_binding, ty%first_binding + ty%n_binding - 1
                    if (m%bindings(i)%kind == BINDING_FINAL .and. k /= 0) cycle
                    replaced = .false.
                    if (m%bindings(i)%kind == BINDING_SPECIFIC) then
                        do j = 1, size(ids)
                            if (m%bindings(ids(j))%kind == BINDING_SPECIFIC .and. &
                                    m%bindings(ids(j))%name == m%bindings(i)%name) then
                                ids(j) = i
                                replaced = .true.
                                exit
                            end if
                        end do
                    end if
                    if (.not. replaced) ids = [ids, i]
                end do
            end associate
        end do
    end function

    !> Tests whether a type can be reached by USE of its module.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type.
    !! @return `.true.` for a public type of a module.
    !!
    !! @ingroup group_model
    logical function is_public_type(m, t) result(yes)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t

        yes = m%types(t)%access == ACCESS_PUBLIC
    end function

    !> Returns the components of a type that code using its module can
    !! access.
    !!
    !! These are the components metafor can reflect.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] t
    !!   The type.
    !! @return The public components in `vars`, inherited ones included, in
    !!   structure constructor order.
    !!
    !! @ingroup group_model
    function public_components(m, t) result(ids)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t
        integer, allocatable       :: ids(:)
        !private
        integer, allocatable :: all(:)
        integer :: i

        all = m%all_components(t)
        allocate(ids(0))
        do i = 1, size(all)
            if (m%vars(all(i))%access == ACCESS_PUBLIC) ids = [ids, all(i)]
        end do
    end function

    !> @cond
    !> chain(0) = t, chain(1) its parent, ...; returns the index of the last.
    integer function chain_of(m, t, chain) result(n)
        class(model), intent(in)   :: m
        integer, intent(in)        :: t
        integer, intent(out)       :: chain(0:64)
        !private
        integer :: k, j
        logical :: seen

        n = 0
        chain(0) = t
        k = m%types(t)%parent
        do while (k > 0 .and. n < 64)
            seen = .false.
            do j = 0, n
                if (chain(j) == k) seen = .true.
            end do
            if (seen) exit
            n = n + 1
            chain(n) = k
            k = m%types(k)%parent
        end do
    end function

    !> @endcond

    !> Tests whether a name is that of an intrinsic module.
    !!
    !! The intrinsic modules are the standard ones, which USE may name
    !! without INTRINSIC, and the OpenMP and OpenACC modules.
    !!
    !! @param[in] name
    !!   The module name, in lower case.
    !! @return `.true.` for `iso_fortran_env`, `iso_c_binding`, the IEEE
    !!   modules, `omp_lib`, `omp_lib_kinds` and `openacc`.
    !!
    !! @ingroup group_model
    pure logical function is_intrinsic_module(name) result(yes)
        character(*), intent(in) :: name

        select case (name)
        case ('iso_fortran_env', 'iso_c_binding', 'ieee_arithmetic', 'ieee_exceptions', 'ieee_features', &
                    'omp_lib', 'omp_lib_kinds', 'openacc')
            yes = .true.
        case default
            yes = .false.
        end select
    end function

    ! ------------------------------------------------------------------
    ! Fortran text
    ! ------------------------------------------------------------------

    !> Returns a type specification as Fortran text.
    !!
    !! @param[in] ts
    !!   The type specification.
    !! @return The text as in a declaration, such as `real(dp)`,
    !!   `character(len=:)`, `type(point_t)`, `class(*)` or `procedure(f)`;
    !!   `''` for `TS_NONE`.
    !!
    !! @ingroup group_model
    function typespec_text(ts) result(s)
        type(typespec), intent(in)   :: ts
        character(:), allocatable    :: s

        select case (ts%base)
        case (TS_INTEGER); s = 'integer' // kind_part(ts%kind)
        case (TS_REAL); s = 'real' // kind_part(ts%kind)
        case (TS_COMPLEX); s = 'complex' // kind_part(ts%kind)
        case (TS_LOGICAL); s = 'logical' // kind_part(ts%kind)
        case (TS_CHARACTER)
            s = 'character'
            if (ts%len /= '' .and. ts%kind /= '') then
                s = s // '(len=' // ts%len // ', kind=' // ts%kind // ')'
            else if (ts%len /= '') then
                s = s // '(len=' // ts%len // ')'
            else if (ts%kind /= '') then
                s = s // '(kind=' // ts%kind // ')'
            end if
        case (TS_TYPE, TS_CLASS)
            s = merge('type ', 'class', ts%base == TS_TYPE)
            s = trim(s) // '(' // ts%name
            if (ts%params /= '') s = s // '(' // ts%params // ')'
            s = s // ')'
        case (TS_PROCEDURE); s = 'procedure(' // ts%name // ')'
        case default; s = ''
        end select
    contains
        function kind_part(k) result(p)
            character(*), intent(in)  :: k
            character(:), allocatable :: p

            p = ''
            if (k /= '') p = '(' // k // ')'
        end function
    end function

    !> Returns the declaration of a data entity as Fortran text.
    !!
    !! The attributes come in a fixed order; access attributes are left out.
    !!
    !! @param[in] v
    !!   The entity.
    !! @return The declaration, such as `real(dp), allocatable :: x(:, :)`
    !!   or `integer, parameter :: n = 3`; the name alone for an entity
    !!   without a declared type.
    !!
    !! @ingroup group_model
    function decl_text(v) result(s)
        type(data_entity), intent(in) :: v
        character(:), allocatable     :: s

        s = typespec_text(v%ts)
        call attr(ATTR_PARAMETER, 'parameter')
        call attr(ATTR_KIND, 'kind')
        call attr(ATTR_LEN, 'len')
        call attr(ATTR_ALLOCATABLE, 'allocatable')
        call attr(ATTR_POINTER, 'pointer')
        call attr(ATTR_TARGET, 'target')
        call attr(ATTR_CONTIGUOUS, 'contiguous')
        call attr(ATTR_OPTIONAL, 'optional')
        select case (v%intent)
        case (INTENT_IN); call add('intent(in)')
        case (INTENT_OUT); call add('intent(out)')
        case (INTENT_INOUT); call add('intent(inout)')
        end select
        call attr(ATTR_VALUE, 'value')
        call attr(ATTR_SAVE, 'save')
        call attr(ATTR_PROTECTED, 'protected')
        call attr(ATTR_VOLATILE, 'volatile')
        call attr(ATTR_ASYNCHRONOUS, 'asynchronous')
        if (iand(v%attrs, ATTR_BIND_C) /= 0) then
            if (v%bind_name /= '') then
                call add('bind(c, name=' // v%bind_name // ')')
            else
                call add('bind(c)')
            end if
        end if
        call attr(ATTR_NOPASS, 'nopass')
        if (iand(v%attrs, ATTR_PASS) /= 0) then
            if (v%pass /= '') then
                call add('pass(' // v%pass // ')')
            else
                call add('pass')
            end if
        end if
        call attr(ATTR_EXTERNAL, 'external')
        call attr(ATTR_INTRINSIC, 'intrinsic')
        if (s == '') then
            ! Implicitly typed, nothing declared.
            s = v%name
        else
            s = s // ' :: ' // v%name
        end if
        if (v%rank /= 0) s = s // '(' // v%shape // ')'
        if (v%corank /= 0) s = s // '[' // v%coshape // ']'
        if (v%init /= '') then
            if (v%pointer_init) then
                s = s // ' => ' // v%init
            else
                s = s // ' = ' // v%init
            end if
        end if
    contains
        subroutine attr(bit, word)
            integer, intent(in)      :: bit
            character(*), intent(in) :: word

            if (iand(v%attrs, bit) /= 0) call add(word)
        end subroutine

        subroutine add(word)
            character(*), intent(in) :: word

            if (s == '') then
                s = word
            else
                s = s // ', ' // word
            end if
        end subroutine
    end function

    !> Appends a name to a list.
    !!
    !! Not `list = [list, name_entry(s)]`: gfortran 13 loses the text when `s` is
    !! an expression.
    !!
    !! @param[inout] list
    !!   The list, allocated.
    !! @param[in] s
    !!   The name.
    !!
    !! @ingroup group_model
    subroutine append_name(list, s)
        type(name_entry), allocatable, intent(inout) :: list(:)
        character(*), intent(in)                     :: s
        !private
        type(name_entry), allocatable :: longer(:)
        integer :: i

        allocate(longer(size(list) + 1))
        do i = 1, size(list)
            call move_alloc(list(i)%s, longer(i)%s)
        end do
        longer(size(longer))%s = s
        call move_alloc(longer, list)
    end subroutine

end module

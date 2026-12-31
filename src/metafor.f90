! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_runtime Runtime API
!! Run-time reflection of derived types: names, fields and bindings.
!!
!! Module `metafor` is what a program uses at run time. Given any object, it
!! tells the name of its dynamic type, lists its fields and bindings, reads
!! and sets fields by name, and calls bindings by name with arguments of any
!! type and rank.
!!
!! Features:
!! - type queries: @ref metafor::type_name "type_name", @ref
!!   metafor::qualified_type_name "qualified_type_name", @ref
!!   metafor::extends_type "extends_type", @ref metafor::find_type
!!   "find_type", @ref metafor::registered_types "registered_types";
!! - fields: @ref metafor::fields "fields", @ref metafor::field_names
!!   "field_names", @ref metafor::get "get" (a pointer to a component),
!!   @ref metafor::set "set";
!! - bindings: @ref metafor::bindings "bindings", @ref metafor::invoke
!!   "invoke" for subroutines, @ref metafor::evaluate "evaluate" for
!!   functions, with up to @ref metafor::max_arguments "MAX_ARGUMENTS"
!!   arguments; a generic binding resolves to the specific whose dummy
!!   arguments match;
!! - errors reported by a `stat` argument (`META_*`) or, without one, by
!!   stopping the program with a message.
!!
!! @par Design decisions
!! This module is hand-written and stable. What it knows about the types of
!! a program comes from code that @ref group_generator writes: the submodule
!! `metafor:registry`, which lists the reflected types, and one descendant
!! submodule per type, which extends @ref metafor::type_descriptor
!! "type_descriptor". Rebuilding the program after regenerating is all it
!! takes to reflect new types. The generated code reaches the types by USE,
!! so only public types and their public components and bindings can be
!! reflected.
!!
!! @par
!! @ref metafor::invoke "invoke" and @ref metafor::evaluate "evaluate"
!! point at each argument rather than pass it on, so the binding works on
!! the argument itself and an argument may be an output. The generated code
!! checks the rank of each argument, then its type and kind by SELECT TYPE,
!! and calls the binding directly. (ifx 2024.2 refuses a polymorphic
!! assumed-rank actual argument for a dummy that is not INTENT(IN), error
!! #8788, which rules out passing the arguments on.)
!!
!! @par Limitations
!! - An object whose fields are read with @ref metafor::get "get" must be a
!!   TARGET: the value points into it.
!! - A constant or an expression must not be given for an argument that the
!!   binding defines.
!! - Optional arguments may be left out only at the end, and `stat` must be
!!   given by keyword (`stat=st`).
!! - A binding with a POINTER or ALLOCATABLE dummy it may change
!!   (INTENT(INOUT), INTENT(OUT) or none) is listed but cannot be called:
!!   the argument reaches it without these attributes. With INTENT(IN), a
!!   POINTER dummy is associated with the argument and an ALLOCATABLE dummy
!!   gets an allocated copy.
!! - A POINTER function result is copied into the result variable.
!!
!! @section runtime_examples Examples
!!
!! 1. The type and fields of an object:
!! @code{.f90}
!!    use metafor
!!    type(circle_t), target :: c
!!
!!    print '(a)', type_name(c)                 ! circle_t
!!    print '(a)', qualified_type_name(c)       ! shapes::circle_t
!!    print '(*(a,1x))', field_names(c)         ! label center radius
!!    print '(l1)', extends_type(c, 'shape_t')  ! T
!!    ...
!! @endcode
!!
!! 2. Read and set fields by name:
!! @code{.f90}
!!    type(value_ref) :: v
!!
!!    call set(c, 'radius', 2.0_dp)
!!    v = get(c, 'radius')                      ! a pointer to c%radius
!!    print '(a)', value_text(v)                ! 2.0 as written by g0
!!    select type (r => v%scalar)
!!    type is (real(dp))
!!        r = 3.0_dp                            ! changes c%radius
!!    end select
!!    ...
!! @endcode
!!
!! 3. Call bindings by name:
!! @code{.f90}
!!    class(*), allocatable :: res
!!
!!    call invoke(c, 'grow')                    ! call c%grow()
!!    call invoke(c, 'move', 1.0_dp, 2.0_dp)    ! call c%move(1.0_dp, 2.0_dp)
!!    call evaluate(c, 'area', res)             ! res = c%area()
!!    ...
!! @endcode
!!
!! 4. Handle errors with stat, and walk every field:
!! @code{.f90}
!!    type(field_info), allocatable :: f(:)
!!    integer :: st, i
!!
!!    call invoke(c, 'resize', 'big', stat=st)
!!    if (st == META_BAD_ARGUMENTS) print '(a)', 'resize takes a number'
!!    f = fields(c)
!!    do i = 1, size(f)
!!        v = get(c, i, stat=st)
!!        print '(a," = ",a)', f(i)%declaration, value_text(v)
!!    end do
!!    ...
!! @endcode
module metafor
    use, intrinsic :: iso_fortran_env, only: compiler_version, int8, &
            int16, &
            int32, &
            int64, &
            real32, &
            real64
    implicit none
    private

    public :: type_descriptor, descriptor_slot, field_info, binding_info, value_ref
    public :: type_name, qualified_type_name, type_info, find_type, is_registered, extends_type, &
            registered_types
    public :: fields, field_count, field_names, has_field, get, set
    public :: mf_point_text, mf_point_element, mf_keep_text   ! for the generated code
    public :: bindings, binding_names, invoke, evaluate, create
    public :: value_text, character_elements

    ! Status codes (stat arguments)
    !> Status: success.
    !! @ingroup group_runtime
    integer, parameter, public :: META_OK = 0, META_UNKNOWN_TYPE = 1, META_UNKNOWN_FIELD = 2, &
            META_TYPE_MISMATCH = 3, META_NOT_SETTABLE = 4, META_UNKNOWN_BINDING = 5, &
            META_NOT_CALLABLE = 6, META_NOT_DEFINED = 7, META_BAD_ARGUMENTS = 8, &
            META_BAD_RESULT = 9, META_NOT_CREATABLE = 10
    !> @var meta_unknown_type
    !! Status: the dynamic type of the object is not reflected.
    !! @ingroup group_runtime
    !> @var meta_unknown_field
    !! Status: the type has no such field.
    !! @ingroup group_runtime
    !> @var meta_type_mismatch
    !! Status: the value has another type, kind or rank than the field.
    !! @ingroup group_runtime
    !> @var meta_not_settable
    !! Status: the field cannot be set (pointer, polymorphic, procedure pointer, coarray, ...).
    !! @ingroup group_runtime
    !> @var meta_unknown_binding
    !! Status: the type has no such binding.
    !! @ingroup group_runtime
    !> @var meta_not_callable
    !! Status: the binding cannot be called, or not so (a function by invoke, a subroutine by evaluate).
    !! @ingroup group_runtime
    !> @var meta_not_defined
    !! Status: the field is an unallocated allocatable or a disassociated pointer.
    !! @ingroup group_runtime
    !> @var meta_bad_arguments
    !! Status: the arguments match no specific in number, type, kind or rank.
    !! @ingroup group_runtime
    !> @var meta_bad_result
    !! Status: the result variable has another rank than the function result.
    !! @ingroup group_runtime
    !> @var meta_not_creatable
    !! Status: the type cannot be created (abstract, or not reflected with
    !! the code that creates it).
    !! @ingroup group_runtime

    ! field_info%flags
    !> Field flag: the component is ALLOCATABLE.
    !! @ingroup group_runtime
    integer, parameter, public :: FIELD_ALLOCATABLE = 1, FIELD_POINTER = 2, FIELD_POLYMORPHIC = 4, &
            FIELD_SETTABLE = 8, FIELD_PROCEDURE = 16
    !> @var field_pointer
    !! Field flag: the component is a POINTER.
    !! @ingroup group_runtime
    !> @var field_polymorphic
    !! Field flag: the component is polymorphic (CLASS).
    !! @ingroup group_runtime
    !> @var field_settable
    !! Field flag: the component can be set with set.
    !! @ingroup group_runtime
    !> @var field_procedure
    !! Field flag: the component is a procedure pointer.
    !! @ingroup group_runtime

    ! binding_info%kind
    !> Binding kind: a subroutine, called with invoke.
    !! @ingroup group_runtime
    integer, parameter, public :: BINDING_SUBROUTINE = 1, BINDING_FUNCTION = 2
    !> @var binding_function
    !! Binding kind: a function, called with evaluate.
    !! @ingroup group_runtime

    !> The most arguments invoke and evaluate pass to a binding, after the object.
    !! @ingroup group_runtime
    integer, parameter, public :: MAX_ARGUMENTS = 8

    !> A field of a reflected type: one of its components, inherited ones
    !! included.
    !!
    !! Its fields are:
    !! - `name`: the component;
    !! - `declaration`: its declaration as written in Fortran, such as
    !!   `real(rp), allocatable :: a(:, :)`;
    !! - `type_name`: `integer`, `real`, `complex`, `logical`, `character`,
    !!   the name of a derived type, or `*` for `CLASS(*)`;
    !! - `type_module`: for a derived type, the module that defines it (so
    !!   `type_module // '::' // type_name` names it for @ref metafor::find_type
    !!   "find_type" and @ref metafor::create "create"); `''` for an
    !!   intrinsic type, `CLASS(*)` or a type metafor could not resolve;
    !! - `kind`: the kind parameter as written, `''` for the default;
    !! - `owner`: the type that declares it, `module::type`;
    !! - `rank`: its rank; `flags`: `FIELD_*` bits.
    !!
    !! @section field_info_examples Examples
    !! @code{.f90}
    !!    type(field_info), allocatable :: f(:)
    !!
    !!    f = fields(c)
    !!    do i = 1, size(f)
    !!        if (iand(f(i)%flags, FIELD_SETTABLE) /= 0) print '(a)', f(i)%name
    !!    end do
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_runtime
    type :: field_info
        character(:), allocatable :: name, declaration
        character(:), allocatable :: type_name, type_module, kind
        character(:), allocatable :: owner
        integer :: rank = 0, flags = 0
    end type

    !> A binding of a reflected type: a subroutine, called by invoke, or a
    !! function, called by evaluate.
    !!
    !! Its fields are:
    !! - `name`: the binding; `kind`: `BINDING_SUBROUTINE` or
    !!   `BINDING_FUNCTION`;
    !! - `callable`: whether the generated code can match its dummy
    !!   arguments at run time;
    !! - `generic`: whether it is a generic binding, resolved among its
    !!   specifics at each call;
    !! - `min_args`, `max_args`: how many arguments it takes besides the
    !!   object, over all specifics for a generic binding.
    !!
    !! @section binding_info_examples Examples
    !! @code{.f90}
    !!    type(binding_info), allocatable :: b(:)
    !!
    !!    b = bindings(c)
    !!    do i = 1, size(b)
    !!        if (b(i)%callable) print '(a,1x,i0,"-",i0)', b(i)%name, b(i)%min_args, b(i)%max_args
    !!    end do
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_runtime
    type :: binding_info
        character(:), allocatable :: name
        integer :: kind = BINDING_SUBROUTINE
        logical :: callable = .false.
        logical :: generic = .false.
        integer :: min_args = 0, max_args = 0
    end type

    !> The value of a field: a pointer to the component.
    !!
    !! The pointer of the field's rank is associated: `scalar`, or `r1` to
    !! `r7` for an array. `rank` is that rank, and `defined` is `.false.`
    !! when nothing could be pointed at: an unallocated allocatable, a
    !! disassociated pointer, or a field that cannot be read. Writing
    !! through the pointer changes the object.
    !!
    !! `at(i)`, or `at([i, j])` for a higher rank, points at one element. Use
    !! it rather than `r1(i)` when the elements may be characters: gfortran
    !! (13 and 14 at least) steps through the character array of a `CLASS(*)`
    !! pointer component by one character instead of one element, and `r1(2)`
    !! starts at the second character of `r1(1)`. The whole array, `r1`, is
    !! right in `SELECT TYPE (x => v%r1)`. The subscripts are those of the
    !! component; the result is null when they are not in its bounds, or not
    !! as many as its rank.
    !!
    !! With LFortran (0.71 at least), a pointer to a character array does not
    !! outlive the procedure that sets it: `r1` to `r7` then point at a copy
    !! of such an array, to be read only. `at` still points into the object.
    !! The copy, and what `at` allocates to point at a character element, are
    !! not deallocated.
    !!
    !! @section value_ref_examples Examples
    !! @code{.f90}
    !!    type(value_ref) :: v
    !!
    !!    v = get(c, 'center')
    !!    if (v%defined .and. v%rank == 1) then
    !!        select type (x => v%r1)
    !!        type is (real(dp))
    !!            print *, sum(x)
    !!        end select
    !!    end if
    !!
    !!    v = get(c, 'names')
    !!    do i = 1, size(v%r1)
    !!        select type (name => v%at(i))
    !!        type is (character(*))
    !!            print *, trim(name)
    !!        end select
    !!    end do
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_runtime
    type :: value_ref
        class(*), pointer :: scalar => null()
        class(*), pointer :: r1(:) => null()
        class(*), pointer :: r2(:, :) => null()
        class(*), pointer :: r3(:, :, :) => null()
        class(*), pointer :: r4(:, :, :, :) => null()
        class(*), pointer :: r5(:, :, :, :, :) => null()
        class(*), pointer :: r6(:, :, :, :, :, :) => null()
        class(*), pointer :: r7(:, :, :, :, :, :, :) => null()
        integer :: rank = 0
        logical :: defined = .false.
        ! The object and its field, for at: see mf_point_text.
        class(*), pointer, private :: owner => null()
        integer, private :: field = 0
    contains
        procedure, private :: value_at_index, value_at_indices
        generic, public :: at => value_at_index, value_at_indices
    end type

    !> @cond
    !> An argument of invoke or evaluate: a pointer to it, the one of its
    !> rank. No default initialization: bind_argument sets every component.
    !> (A local array of a type with default initialization in evaluate,
    !> which has a polymorphic assumed-rank allocatable dummy, makes ifx
    !> 2024.2 corrupt the heap.) Private: only the generated submodules,
    !> which see this module's private entities, use it.
    type :: argument_ref
        class(*), pointer :: scalar
        class(*), pointer :: r1(:)
        class(*), pointer :: r2(:, :)
        class(*), pointer :: r3(:, :, :)
        class(*), pointer :: r4(:, :, :, :)
        class(*), pointer :: r5(:, :, :, :, :)
        class(*), pointer :: r6(:, :, :, :, :, :)
        class(*), pointer :: r7(:, :, :, :, :, :, :)
        integer :: rank
    end type

    !> The result of a function binding, set by the generated code: the
    !> component of its rank is allocated (unless it is a disassociated
    !> pointer). Private, as argument_ref.
    type :: call_result
        class(*), allocatable :: scalar
        class(*), allocatable :: r1(:)
        class(*), allocatable :: r2(:, :)
        class(*), allocatable :: r3(:, :, :)
        class(*), allocatable :: r4(:, :, :, :)
        class(*), allocatable :: r5(:, :, :, :, :)
        class(*), allocatable :: r6(:, :, :, :, :, :)
        class(*), allocatable :: r7(:, :, :, :, :, :, :)
        integer :: rank = -1
    end type
    !> @endcond

    !> What metafor knows about one reflected type.
    !!
    !! The generated code extends this type once per reflected type and
    !! overrides the procedures that apply to it: `is_type_of` tells whether
    !! an object has the described type, and `get_field`, `set_field`,
    !! `invoke_binding` and `evaluate_binding` do the work of @ref
    !! metafor::get "get", @ref metafor::set "set", @ref metafor::invoke
    !! "invoke" and @ref metafor::evaluate "evaluate". Programs get
    !! descriptors from @ref metafor::type_info "type_info" and @ref
    !! metafor::find_type "find_type", and read their fields:
    !! - `name`, `module`: the type and its module, in lower case;
    !! - `parent`: the parent type as `module::type`, `''` for none;
    !! - `abstract`: whether the type is abstract;
    !! - `fields`, `bindings`: its fields and bindings;
    !! - `creatable`: whether @ref metafor::create "create" can make one;
    !! - `constructor`: allocated when the module has a custom constructor
    !!   (a generic interface named after the type): its numbers of
    !!   arguments, and whether one of its specifics can be called by name.
    !!
    !! @section type_descriptor_examples Examples
    !! @code{.f90}
    !!    class(type_descriptor), pointer :: d
    !!
    !!    d => find_type('shapes::circle_t')
    !!    if (associated(d)) then
    !!        print '(a," extends ",a)', d%qualified_name(), d%parent
    !!        print '(i0)', d%field_index('radius')
    !!    end if
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_runtime
    type, abstract :: type_descriptor
        character(:), allocatable :: name, module, parent   ! parent: 'module::type' or ''
        logical :: abstract = .false.
        type(field_info), allocatable :: fields(:)
        type(binding_info), allocatable :: bindings(:)
        logical :: creatable = .false.
        type(binding_info), allocatable :: constructor
    contains
        procedure(is_type_of_iface), deferred :: is_type_of
        procedure :: get_field => no_get_field
        procedure :: set_field => no_set_field
        procedure :: point_element => no_point_element
        procedure :: invoke_binding => no_invoke_binding
        procedure :: evaluate_binding => no_evaluate_binding
        procedure :: create_instance => no_create_instance
        procedure :: qualified_name => descriptor_qualified_name
        procedure :: field_index, binding_index
    end type

    abstract interface
        !> Tests whether the dynamic type of an object is the described
        !! type.
        !!
        !! @param[in] self
        !!   The descriptor.
        !! @param[in] obj
        !!   The object.
        !! @return `.true.` when `obj` has exactly the described type, not an
        !!   extension of it.
        !!
        !! @ingroup group_runtime
        logical function is_type_of_iface(self, obj)
            import :: type_descriptor
            implicit none
            class(type_descriptor), intent(in) :: self
            class(*), intent(in)               :: obj
        end function
    end interface

    !> One entry of the table of reflected types: a descriptor.
    !!
    !! The generated `registry` submodule fills a table of these, one per
    !! reflected type.
    !!
    !! @section descriptor_slot_examples Examples
    !! @code{.f90}
    !!    ! In the generated registry:
    !!    allocate (table(1)%d, source=mf_make_shapes__circle_t())
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_runtime
    type :: descriptor_slot
        class(type_descriptor), allocatable :: d !< The descriptor.
    end type

    interface
        !> @cond
        !> The descriptors of every reflected type. Implemented by the
        !> generated submodule metafor:registry.
        module subroutine register_types(table)
            implicit none
            type(descriptor_slot), allocatable, intent(out) :: table(:)
        end subroutine
        !> @endcond
    end interface

    !> Returns a field of an object, by name or by position.
    !!
    !! `v = get(obj, name [, stat])` or `v = get(obj, i [, stat])`. The
    !! result points at the component of `obj`, so `obj` must be a TARGET
    !! and stay alive while the value is used. Names compare in any case;
    !! positions follow @ref metafor::fields "fields". Unlike @ref
    !! metafor::set "set", a failure never stops the program: the value is
    !! then undefined.
    !!
    !! @param[in] obj
    !!   The object, a TARGET.
    !! @param[in] name
    !!   The name of the field (or `i`, its position).
    !! @param[out] stat
    !!   `META_OK`, `META_UNKNOWN_TYPE`, `META_UNKNOWN_FIELD` or
    !!   `META_NOT_DEFINED` (optional).
    !! @return A @ref metafor::value_ref "value_ref" pointing at the component.
    !!
    !! @ingroup group_runtime
    interface get
        module procedure get_by_name, get_by_index
    end interface

    !> Calls a function binding by name and returns its result.
    !!
    !! `call evaluate(obj, name, res [, a1, ..., a8] [, stat=st])` sets `res`
    !! to `obj%name(a1, ...)`. The arguments are matched as for @ref
    !! metafor::invoke "invoke". `res` is a `CLASS(*), ALLOCATABLE` variable
    !! of the rank of the result, scalar or array; a POINTER result is
    !! copied. Without `stat`, a failure stops the program.
    !!
    !! @param[inout] obj
    !!   The object, a TARGET.
    !! @param[in] name
    !!   The name of the binding, in any case.
    !! @param[out] res
    !!   The result, `CLASS(*), ALLOCATABLE`, of rank 0 to 7.
    !! @param a1
    !!   The arguments after the passed object, up to eight (optional).
    !! @param[out] stat
    !!   `META_OK` or the reason for the failure, such as
    !!   `META_NOT_CALLABLE`, `META_BAD_ARGUMENTS` or `META_BAD_RESULT`, or
    !!   `META_NOT_DEFINED` when the function returned a disassociated
    !!   pointer: `res` is then unallocated (optional, by keyword).
    !!
    !! @ingroup group_runtime
    interface evaluate
        module procedure evaluate_0, evaluate_1, evaluate_2, evaluate_3, evaluate_4, evaluate_5, &
                evaluate_6, evaluate_7
    end interface

    type(descriptor_slot), allocatable, target, save :: table(:)

    ! LFortran 0.71 keeps the length of a character array in the procedure that
    ! points at it: see mf_point_text and mf_point_element.
    logical, parameter :: LFORTRAN = index(compiler_version(), 'LFortran') > 0

    !> A pointer to a string whose length is in allocated memory.
    type :: string_pointer
        character(:), pointer :: s => null()
    end type

contains

    ! ------------------------------------------------------------------
    ! Types
    ! ------------------------------------------------------------------

    !> Returns the name of the dynamic type of an object.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return The name of its reflected derived type, such as `circle_t`;
    !!   `integer`, `real`, `complex`, `logical` or `character` for the
    !!   intrinsic types (of the kinds of `iso_fortran_env`); `''` otherwise.
    !!
    !! @ingroup group_runtime
    function type_name(obj) result(name)
        class(*), intent(in)      :: obj
        character(:), allocatable :: name
        !private
        class(type_descriptor), pointer :: d

        select type (obj)
        type is (integer(int8)); name = 'integer'
        type is (integer(int16)); name = 'integer'
        type is (integer(int32)); name = 'integer'
        type is (integer(int64)); name = 'integer'
        type is (real(real32)); name = 'real'
        type is (real(real64)); name = 'real'
        type is (complex(real32)); name = 'complex'
        type is (complex(real64)); name = 'complex'
        type is (logical); name = 'logical'
        type is (character(*)); name = 'character'
        class default
            d => type_info(obj)
            name = ''
            if (associated(d)) name = d%name
        end select
    end function

    !> Returns the qualified name of the dynamic type of an object.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return `module::type` when its dynamic type is reflected, else `''`.
    !!
    !! @ingroup group_runtime
    function qualified_type_name(obj) result(name)
        class(*), intent(in)      :: obj
        character(:), allocatable :: name
        !private
        class(type_descriptor), pointer :: d

        d => type_info(obj)
        name = ''
        if (associated(d)) name = d%qualified_name()
    end function

    !> Returns the descriptor of the dynamic type of an object.
    !!
    !! The first call fills the table of reflected types.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return A pointer to the descriptor; null when the type is not
    !!   reflected.
    !!
    !! @ingroup group_runtime
    function type_info(obj) result(d)
        class(*), intent(in)            :: obj
        class(type_descriptor), pointer :: d
        !private
        integer :: i

        call ensure_registered()
        d => null()
        do i = 1, size(table)
            if (table(i)%d%is_type_of(obj)) then
                d => table(i)%d
                return
            end if
        end do
    end function

    !> Returns the descriptor of a type, by name.
    !!
    !! @param[in] name
    !!   `type` or `module::type`, in any case. A plain type name finds the
    !!   first reflected type with that name.
    !! @return A pointer to the descriptor; null when there is none.
    !!
    !! @ingroup group_runtime
    function find_type(name) result(d)
        character(*), intent(in)        :: name
        class(type_descriptor), pointer :: d
        !private
        integer :: i
        logical :: qualified

        call ensure_registered()
        qualified = index(name, '::') > 0
        d => null()
        do i = 1, size(table)
            if (qualified) then
                if (table(i)%d%qualified_name() /= lower(name)) cycle
            else
                if (table(i)%d%name /= lower(name)) cycle
            end if
            d => table(i)%d
            return
        end do
    end function

    !> Tests whether the dynamic type of an object is reflected.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return `.true.` when metafor has a descriptor for its type.
    !!
    !! @ingroup group_runtime
    logical function is_registered(obj)
        class(*), intent(in) :: obj

        is_registered = associated(type_info(obj))
    end function

    !> Tests whether the dynamic type of an object is a given type or
    !! extends it.
    !!
    !! The ancestors are followed as far as they are reflected.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @param[in] name
    !!   `type` or `module::type`, in any case.
    !! @return `.true.` when the type of `obj` or one of its reflected
    !!   ancestors has that name.
    !!
    !! @ingroup group_runtime
    logical function extends_type(obj, name) result(yes)
        class(*), intent(in)     :: obj
        character(*), intent(in) :: name
        !private
        class(type_descriptor), pointer :: d
        integer :: steps

        yes = .false.
        d => type_info(obj)
        do steps = 1, 64
            if (.not. associated(d)) return
            if (d%name == lower(name) .or. d%qualified_name() == lower(name)) then
                yes = .true.
                return
            end if
            if (d%parent == '') return
            d => find_type(d%parent)
        end do
    end function

    !> Returns the names of every reflected type.
    !!
    !! @return The qualified names, `module::type`, in the order of the
    !!   registry, padded to the longest.
    !!
    !! @ingroup group_runtime
    function registered_types() result(names)
        character(:), allocatable :: names(:)
        !private
        integer :: i, n

        call ensure_registered()
        n = 0
        do i = 1, size(table)
            n = max(n, len(table(i)%d%qualified_name()))
        end do
        allocate(character(n) :: names(size(table)))
        do i = 1, size(table)
            names(i) = table(i)%d%qualified_name()
        end do
    end function

    ! ------------------------------------------------------------------
    ! Components
    ! ------------------------------------------------------------------

    !> Returns the fields of an object.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return Its public components, inherited ones first; none when its
    !!   type is not reflected.
    !!
    !! @ingroup group_runtime
    function fields(obj) result(f)
        class(*), intent(in)          :: obj
        type(field_info), allocatable :: f(:)
        !private
        class(type_descriptor), pointer :: d

        d => type_info(obj)
        if (associated(d)) then
            f = d%fields
        else
            allocate(f(0))
        end if
    end function

    !> Returns the number of fields of an object.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return The size of @ref metafor::fields "fields(obj)"; 0 when its
    !!   type is not reflected.
    !!
    !! @ingroup group_runtime
    integer function field_count(obj) result(n)
        class(*), intent(in) :: obj
        !private
        class(type_descriptor), pointer :: d

        d => type_info(obj)
        n = 0
        if (associated(d)) n = size(d%fields)
    end function

    !> Returns the names of the fields of an object.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return The names in the order of @ref metafor::fields "fields",
    !!   padded to the longest; none when its type is not reflected.
    !!
    !! @ingroup group_runtime
    function field_names(obj) result(names)
        class(*), intent(in)      :: obj
        character(:), allocatable :: names(:)
        !private
        class(type_descriptor), pointer :: d
        integer :: i, n

        d => type_info(obj)
        if (.not. associated(d)) then
            allocate(character(0) :: names(0))
            return
        end if
        n = 0
        do i = 1, size(d%fields)
            n = max(n, len(d%fields(i)%name))
        end do
        allocate(character(n) :: names(size(d%fields)))
        do i = 1, size(d%fields)
            names(i) = d%fields(i)%name
        end do
    end function

    !> Tests whether an object has a field.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @param[in] name
    !!   The name of the field, in any case.
    !! @return `.true.` when the type of `obj` is reflected and has that
    !!   field.
    !!
    !! @ingroup group_runtime
    logical function has_field(obj, name)
        class(*), intent(in)     :: obj
        character(*), intent(in) :: name
        !private
        class(type_descriptor), pointer :: d

        d => type_info(obj)
        has_field = .false.
        if (associated(d)) has_field = d%field_index(name) > 0
    end function

    !> Returns the field of an object named `name` (see @ref metafor::get "get").
    !!
    !! @param[in] obj
    !!   The object, a TARGET.
    !! @param[in] name
    !!   The name of the field, in any case.
    !! @param[out] stat
    !!   The status (optional).
    !! @return The value of the field.
    !!
    !! @ingroup group_runtime
    function get_by_name(obj, name, stat) result(v)
        class(*), intent(in), target   :: obj
        character(*), intent(in)       :: name
        integer, intent(out), optional :: stat
        type(value_ref)                :: v
        !private
        class(type_descriptor), pointer :: d
        integer :: i, st

        d => type_info(obj)
        if (.not. associated(d)) then
            st = META_UNKNOWN_TYPE
        else
            i = d%field_index(name)
            if (i == 0) then
                st = META_UNKNOWN_FIELD
            else
                v = d%get_field(obj, i)
                call settle(v, d%fields(i)%rank)
                st = merge(META_OK, META_NOT_DEFINED, v%defined)
            end if
        end if
        if (present(stat)) stat = st
    end function

    !> Returns field `i` of an object (see @ref metafor::get "get").
    !!
    !! @param[in] obj
    !!   The object, a TARGET.
    !! @param[in] i
    !!   The position of the field, in the order of @ref metafor::fields
    !!   "fields(obj)".
    !! @param[out] stat
    !!   The status (optional).
    !! @return The value of the field.
    !!
    !! @ingroup group_runtime
    function get_by_index(obj, i, stat) result(v)
        class(*), intent(in), target   :: obj
        integer, intent(in)            :: i
        integer, intent(out), optional :: stat
        type(value_ref)                :: v
        !private
        class(type_descriptor), pointer :: d
        integer :: st

        d => type_info(obj)
        if (.not. associated(d)) then
            st = META_UNKNOWN_TYPE
        else if (i < 1 .or. i > size(d%fields)) then
            st = META_UNKNOWN_FIELD
        else
            v = d%get_field(obj, i)
            call settle(v, d%fields(i)%rank)
            st = merge(META_OK, META_NOT_DEFINED, v%defined)
        end if
        if (present(stat)) stat = st
    end function

    !> Sets a field of an object, by name.
    !!
    !! The value must have the type, kind and rank of the component, and is
    !! stored by intrinsic assignment: an allocatable component takes the
    !! shape of the value, an explicit-shape array needs a value of its
    !! shape. Without `stat`, a failure stops the program.
    !!
    !! @warning gfortran (13 and 14 at least) takes the wrong elements, or
    !! crashes, for a section of a deferred-length character array, such as
    !! `a(2:3)` of `character(:), allocatable :: a(:)`: it finds them with a
    !! length that is not set yet. This happens in the caller, whatever is
    !! called. Pass the whole array, or select with @ref
    !! metafor::character_elements "character_elements":
    !! `call set(obj, 'names', character_elements(a, [2, 3]))`.
    !!
    !! @param[inout] obj
    !!   The object, a TARGET.
    !! @param[in] name
    !!   The name of the field, in any case.
    !! @param[in] value
    !!   The value, of any rank.
    !! @param[out] stat
    !!   `META_OK`, `META_UNKNOWN_TYPE`, `META_UNKNOWN_FIELD`,
    !!   `META_NOT_SETTABLE` or `META_TYPE_MISMATCH` (optional).
    !!
    !! @ingroup group_runtime
    subroutine set(obj, name, value, stat)
        class(*), intent(inout), target :: obj
        character(*), intent(in)        :: name
        class(*), intent(in)            :: value(..)
        integer, intent(out), optional  :: stat
        !private
        class(type_descriptor), pointer :: d
        integer :: i, st

        d => type_info(obj)
        if (.not. associated(d)) then
            st = META_UNKNOWN_TYPE
        else
            i = d%field_index(name)
            if (i == 0) then
                st = META_UNKNOWN_FIELD
            else if (iand(d%fields(i)%flags, FIELD_SETTABLE) == 0) then
                st = META_NOT_SETTABLE
            else
                call d%set_field(obj, i, value, st)
            end if
        end if
        call report(st, stat, 'set', name)
    end subroutine

    !> v%at(i): the element i of a rank-1 value (see value_ref).
    function value_at_index(self, i) result(p)
        class(value_ref), intent(in) :: self
        integer, intent(in)          :: i
        class(*), pointer            :: p

        p => value_at_indices(self, [i])
    end function

    !> v%at([i, j, ...]): an element of a value (see value_ref).
    !! Each array pointer is copied to a local one before it is indexed:
    !! gfortran gets the size of a character element right only then.
    function value_at_indices(self, i) result(p)
        class(value_ref), intent(in) :: self
        integer, intent(in)          :: i(:)
        class(*), pointer            :: p
        !private
        class(type_descriptor), pointer :: d
        class(*), pointer :: a1(:), a2(:, :), a3(:, :, :), a4(:, :, :, :), a5(:, :, :, :, :), &
                a6(:, :, :, :, :, :), a7(:, :, :, :, :, :, :)

        p => null()
        if (.not. self%defined .or. size(i) /= self%rank) return
        select case (self%rank)
        case (0)
            p => self%scalar
        case (1)
            a1 => self%r1
            if (inside(lbound(a1), ubound(a1))) p => a1(i(1))
        case (2)
            a2 => self%r2
            if (inside(lbound(a2), ubound(a2))) p => a2(i(1), i(2))
        case (3)
            a3 => self%r3
            if (inside(lbound(a3), ubound(a3))) p => a3(i(1), i(2), i(3))
        case (4)
            a4 => self%r4
            if (inside(lbound(a4), ubound(a4))) p => a4(i(1), i(2), i(3), i(4))
        case (5)
            a5 => self%r5
            if (inside(lbound(a5), ubound(a5))) p => a5(i(1), i(2), i(3), i(4), i(5))
        case (6)
            a6 => self%r6
            if (inside(lbound(a6), ubound(a6))) p => a6(i(1), i(2), i(3), i(4), i(5), i(6))
        case (7)
            a7 => self%r7
            if (inside(lbound(a7), ubound(a7))) p => a7(i(1), i(2), i(3), i(4), i(5), i(6), i(7))
        end select
        if (associated(p) .and. associated(self%owner)) then
            d => type_info(self%owner)
            call d%point_element(self%owner, self%field, i, p)
        end if
    contains
        logical function inside(lower, upper)
            integer, intent(in) :: lower(:), upper(:)

            inside = all(i >= lower .and. i <= upper)
        end function
    end function

    ! ------------------------------------------------------------------
    ! Bindings
    ! ------------------------------------------------------------------

    !> Returns the bindings of an object.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return Its public bindings, inherited ones included, with
    !!   overridden ones replaced; none when its type is not reflected.
    !!
    !! @ingroup group_runtime
    function bindings(obj) result(b)
        class(*), intent(in)            :: obj
        type(binding_info), allocatable :: b(:)
        !private
        class(type_descriptor), pointer :: d

        d => type_info(obj)
        if (associated(d)) then
            b = d%bindings
        else
            allocate(b(0))
        end if
    end function

    !> Returns the names of the bindings of an object.
    !!
    !! @param[in] obj
    !!   Any object.
    !! @return The names in the order of @ref metafor::bindings "bindings",
    !!   padded to the longest.
    !!
    !! @ingroup group_runtime
    function binding_names(obj) result(names)
        class(*), intent(in)      :: obj
        character(:), allocatable :: names(:)
        !private
        type(binding_info), allocatable :: b(:)
        integer :: i, n

        b = bindings(obj)
        n = 0
        do i = 1, size(b)
            n = max(n, len(b(i)%name))
        end do
        allocate(character(n) :: names(size(b)))
        do i = 1, size(b)
            names(i) = b(i)%name
        end do
    end function

    !> Calls a subroutine binding by name.
    !!
    !! `call invoke(obj, name, a1, a2, ...)` calls `obj%name(a1, a2, ...)`.
    !! The arguments, of any type and rank, are matched by position to the
    !! dummy arguments after the passed object; for a generic binding, the
    !! specific whose dummies match is called. Each argument is passed by
    !! reference, so the binding may change it. Trailing optional arguments
    !! may be left out. Without `stat`, a failure stops the program.
    !! See @ref metafor::character_elements "character_elements" to pass a
    !! section of a character array with gfortran.
    !!
    !! @param[inout] obj
    !!   The object, a TARGET.
    !! @param[in] name
    !!   The name of the binding, in any case.
    !! @param a1
    !!   The first argument after the passed object (optional); `a2` to
    !!   `a8` likewise.
    !! @param a2
    !!   The second argument (optional).
    !! @param a3
    !!   The third argument (optional).
    !! @param a4
    !!   The fourth argument (optional).
    !! @param a5
    !!   The fifth argument (optional).
    !! @param a6
    !!   The sixth argument (optional).
    !! @param a7
    !!   The seventh argument (optional).
    !! @param a8
    !!   The eighth argument (optional).
    !! @param[out] stat
    !!   `META_OK` or the reason for the failure, such as
    !!   `META_UNKNOWN_BINDING`, `META_NOT_CALLABLE` or `META_BAD_ARGUMENTS`
    !!   (optional, by keyword).
    !!
    !! @ingroup group_runtime
    subroutine invoke(obj, name, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target :: obj
        character(*), intent(in)        :: name
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target      :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional  :: stat
        !private
        class(type_descriptor), pointer :: d
        type(argument_ref) :: args(MAX_ARGUMENTS)
        integer :: i, nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call find_binding(obj, name, BINDING_SUBROUTINE, nargs, d, i, st)
        if (st == META_OK) call d%invoke_binding(obj, i, args(1:nargs), st)
        call report(st, stat, 'invoke', name)
    end subroutine

    !> Creates an object of a type given by name.
    !!
    !! `call create(name, res, a1, a2, ...)` is the reflective form of
    !! `res = name(a1, a2, ...)`. When the type's module has a custom
    !! constructor, a generic interface with the name of the type, the
    !! specific whose dummies match the arguments makes the object (as for
    !! @ref metafor::evaluate "evaluate", by type, kind and rank). Without
    !! arguments and without a matching specific, the object is
    !! default-initialized. An abstract type cannot be created. Without
    !! `stat`, a failure stops the program.
    !!
    !! @param[in] name
    !!   The type, as `type` or `module::type`, in any case.
    !! @param[out] res
    !!   The new object, of the dynamic type named.
    !! @param a1
    !!   The first argument of the constructor (optional).
    !! @param a2
    !!   The second argument (optional).
    !! @param a3
    !!   The third argument (optional).
    !! @param a4
    !!   The fourth argument (optional).
    !! @param a5
    !!   The fifth argument (optional).
    !! @param a6
    !!   The sixth argument (optional).
    !! @param a7
    !!   The seventh argument (optional).
    !! @param a8
    !!   The eighth argument (optional).
    !! @param[out] stat
    !!   `META_OK` or the reason for the failure: `META_UNKNOWN_TYPE`,
    !!   `META_NOT_CREATABLE` or `META_BAD_ARGUMENTS` (optional, by keyword).
    !!
    !! @section create_examples Examples
    !! @code{.f90}
    !!    class(*), allocatable :: obj
    !!
    !!    call create('circle_t', obj)                  ! default-initialized
    !!    call create('shapes::circle_t', obj, 2.0_dp)   ! circle_t(2.0_dp)
    !!    call create('shape_t', obj, stat=st)          ! META_NOT_CREATABLE
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_runtime
    subroutine create(name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        class(type_descriptor), pointer :: d
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        d => find_type(name)
        if (.not. associated(d)) then
            st = META_UNKNOWN_TYPE
        else if (d%abstract .or. .not. d%creatable) then
            st = META_NOT_CREATABLE
        else
            call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
            if (nargs < 0) then
                st = META_BAD_ARGUMENTS
            else
                call d%create_instance(args(1:nargs), box, st)
                if (st == META_OK .and. box%rank /= 0) st = META_BAD_RESULT
                ! Copied, not moved: gfortran (14 at least) does not set the hidden
                ! length of a CLASS(*) moved by MOVE_ALLOC, and a later ALLOCATE
                ! with SOURCE= or MOLD= of the result sizes its elements with it.
                if (st == META_OK) allocate(res, source=box%scalar)
            end if
        end if
        call report(st, stat, 'create', name)
    end subroutine

    ! evaluate: one specific per rank of the result variable (a generic
    ! rather than an assumed-rank res: ifx 2024.2 corrupts the heap when a
    ! local scalar CLASS(*), ALLOCATABLE variable is allocated through an
    ! allocatable assumed-rank dummy and then reused).

    subroutine evaluate_0(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 0, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%scalar)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    subroutine evaluate_1(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res(:)
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 1, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%r1)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    subroutine evaluate_2(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res(:, :)
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 2, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%r2)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    subroutine evaluate_3(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res(:, :, :)
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 3, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%r3)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    subroutine evaluate_4(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res(:, :, :, :)
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 4, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%r4)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    subroutine evaluate_5(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res(:, :, :, :, :)
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 5, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%r5)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    subroutine evaluate_6(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res(:, :, :, :, :, :)
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 6, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%r6)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    subroutine evaluate_7(obj, name, res, a1, a2, a3, a4, a5, a6, a7, a8, stat)
        class(*), intent(inout), target    :: obj
        character(*), intent(in)           :: name
        class(*), allocatable, intent(out) :: res(:, :, :, :, :, :, :)
        ! No INTENT: an argument may be an input (an expression) or an output.
        ! allow(C061)
        class(*), optional, target         :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        integer, intent(out), optional     :: stat
        !private
        type(argument_ref) :: args(MAX_ARGUMENTS)
        type(call_result) :: box
        integer :: nargs, st

        call bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        call evaluate_box(obj, name, 7, args, nargs, box, st)
        if (st == META_OK) then
            ! Copied, not moved: see create.
            allocate(res, source=box%r7)
        end if
        call report(st, stat, 'evaluate', name)
    end subroutine

    !> @cond
    !> The result of function binding name of obj, for a result variable of
    !> rank rank, in box.
    subroutine evaluate_box(obj, name, rank, args, nargs, box, st)
        class(*), intent(inout), target  :: obj
        character(*), intent(in)         :: name
        integer, intent(in)              :: rank, nargs
        type(argument_ref), intent(in)   :: args(:)
        type(call_result), intent(inout) :: box
        integer, intent(out)             :: st
        !private
        class(type_descriptor), pointer :: d
        integer :: i

        call find_binding(obj, name, BINDING_FUNCTION, nargs, d, i, st)
        if (st /= META_OK) return
        call d%evaluate_binding(obj, i, args(1:nargs), box, st)
        if (st /= META_OK) return
        if (box%rank /= rank) then
            st = META_BAD_RESULT
        else if (.not. has_result(box)) then
            st = META_NOT_DEFINED
        end if
    end subroutine

    !> Point v at a character array component: a, field i of obj, whose lower
    !> bounds are lower. The generated code does not do it itself: LFortran
    !> 0.71 loses the elements in a pointer assignment from an array known to
    !> be of type character. And as the pointer would hold only until the
    !> return, v gets a copy there, and at asks obj for the element.
    subroutine mf_point_text(v, a, lower, obj, i)
        type(value_ref), intent(inout) :: v
        class(*), intent(in), target   :: a(..), obj
        integer, intent(in)            :: lower(:), i

        if (LFORTRAN) then
            call copy_text(v, a, lower, lower + shape(a) - 1)
            v%owner => obj
            v%field = i
            return
        end if
        select rank (x => a)
        rank(1)
            v%r1(lower(1):) => x
        rank(2)
            v%r2(lower(1):, lower(2):) => x
        rank(3)
            v%r3(lower(1):, lower(2):, lower(3):) => x
        rank(4)
            v%r4(lower(1):, lower(2):, lower(3):, lower(4):) => x
        rank(5)
            v%r5(lower(1):, lower(2):, lower(3):, lower(4):, lower(5):) => x
        rank(6)
            v%r6(lower(1):, lower(2):, lower(3):, lower(4):, lower(5):, lower(6):) => x
        rank(7)
            v%r7(lower(1):, lower(2):, lower(3):, lower(4):, lower(5):, lower(6):, lower(7):) => x
        end select
    end subroutine

    subroutine copy_text(v, a, lower, upper)
        type(value_ref), intent(inout) :: v
        class(*), intent(in)           :: a(..)
        integer, intent(in)            :: lower(:), upper(:)

        select rank (x => a)
        rank(1)
            allocate(v%r1(lower(1):upper(1)), source=x)
        rank(2)
            allocate(v%r2(lower(1):upper(1), lower(2):upper(2)), source=x)
        rank(3)
            allocate(v%r3(lower(1):upper(1), lower(2):upper(2), lower(3):upper(3)), source=x)
        rank(4)
            allocate(v%r4(lower(1):upper(1), lower(2):upper(2), lower(3):upper(3), lower(4):upper(4)), source=x)
        rank(5)
            allocate(v%r5(lower(1):upper(1), lower(2):upper(2), lower(3):upper(3), lower(4):upper(4), &
                    lower(5):upper(5)), source=x)
        rank(6)
            allocate(v%r6(lower(1):upper(1), lower(2):upper(2), lower(3):upper(3), lower(4):upper(4), &
                    lower(5):upper(5), lower(6):upper(6)), source=x)
        rank(7)
            allocate(v%r7(lower(1):upper(1), lower(2):upper(2), lower(3):upper(3), lower(4):upper(4), &
                    lower(5):upper(5), lower(6):upper(6), lower(7):upper(7)), source=x)
        end select
    end subroutine

    !> Point p at c, an element of a character array component.
    subroutine mf_point_element(c, p)
        class(*), intent(in), target   :: c
        class(*), pointer, intent(out) :: p

        p => c
        if (.not. LFORTRAN) return
        select type (c)
        type is (character(*))
            call point_string(c, p)
        end select
    end subroutine

    subroutine point_string(c, p)
        character(*), intent(in), target :: c
        class(*), pointer, intent(out)   :: p
        !private
        type(string_pointer), pointer :: h

        allocate(h)
        h%s => c
        call point_at(h%s, p)
    end subroutine

    subroutine point_at(c, p)
        class(*), intent(in), target   :: c
        class(*), pointer, intent(out) :: p

        p => c
    end subroutine

    !> Copy a function result of type character to res. As for mf_point_text,
    !> LFortran cannot do it where the type is known.
    subroutine mf_keep_text(value, res)
        class(*), intent(in)             :: value(..)
        type(call_result), intent(inout) :: res

        select rank (x => value)
        rank(0)
            allocate(res%scalar, source=x)
        rank(1)
            allocate(res%r1, source=x)
        rank(2)
            allocate(res%r2, source=x)
        rank(3)
            allocate(res%r3, source=x)
        rank(4)
            allocate(res%r4, source=x)
        rank(5)
            allocate(res%r5, source=x)
        rank(6)
            allocate(res%r6, source=x)
        rank(7)
            allocate(res%r7, source=x)
        end select
    end subroutine

    !> Whether box holds a result: not when the function returned a
    !> disassociated pointer.
    logical function has_result(box)
        type(call_result), intent(in) :: box

        select case (box%rank)
        case (0); has_result = allocated(box%scalar)
        case (1); has_result = allocated(box%r1)
        case (2); has_result = allocated(box%r2)
        case (3); has_result = allocated(box%r3)
        case (4); has_result = allocated(box%r4)
        case (5); has_result = allocated(box%r5)
        case (6); has_result = allocated(box%r6)
        case (7); has_result = allocated(box%r7)
        case default; has_result = .false.
        end select
    end function

    !> Point args(k) at each argument ak given; nargs: how many (-1 if one is
    !> present after an absent one, or cannot be bound).
    subroutine bind_arguments(args, nargs, a1, a2, a3, a4, a5, a6, a7, a8)
        type(argument_ref), intent(out)        :: args(:)
        integer, intent(out)                   :: nargs
        class(*), optional, intent(in), target :: a1(..), a2(..), a3(..), a4(..), a5(..), a6(..), a7(..), a8(..)
        !private
        logical :: ok

        ok = .true.
        if (present(a1)) call bind_argument(args(1), a1, ok)
        if (present(a2)) call bind_argument(args(2), a2, ok)
        if (present(a3)) call bind_argument(args(3), a3, ok)
        if (present(a4)) call bind_argument(args(4), a4, ok)
        if (present(a5)) call bind_argument(args(5), a5, ok)
        if (present(a6)) call bind_argument(args(6), a6, ok)
        if (present(a7)) call bind_argument(args(7), a7, ok)
        if (present(a8)) call bind_argument(args(8), a8, ok)
        nargs = argument_count([present(a1), present(a2), present(a3), present(a4), &
                present(a5), present(a6), present(a7), present(a8)], ok)
    end subroutine

    !> The number of arguments given: the leading present ones; -1 if one
    !> is present after an absent one, or if one could not be bound (ok).
    pure integer function argument_count(given, ok) result(n)
        logical, intent(in) :: given(:), ok

        n = count(given)
        if (.not. all(given(1:n)) .or. .not. ok) n = -1
    end function

    !> Point v at the argument a (the pointer of its rank). ok becomes false
    !> for a rank over 7 or an assumed-size array. The pointer stays
    !> associated with the caller's argument after the return (a is a
    !> TARGET, passed without a copy), and it is used only during the call.
    subroutine bind_argument(v, a, ok)
        type(argument_ref), intent(out) :: v
        class(*), intent(in), target    :: a(..)
        logical, intent(inout)          :: ok

        v%scalar => null()
        v%r1 => null()
        v%r2 => null()
        v%r3 => null()
        v%r4 => null()
        v%r5 => null()
        v%r6 => null()
        v%r7 => null()
        v%rank = -1
        select rank (x => a)
        rank(0)
            call point_scalar(v, x)
        rank(1)
            v%r1 => x
        rank(2)
            v%r2 => x
        rank(3)
            v%r3 => x
        rank(4)
            v%r4 => x
        rank(5)
            v%r5 => x
        rank(6)
            v%r6 => x
        rank(7)
            v%r7 => x
        rank default
            ok = .false.
            return
        end select
        v%rank = rank(a)
    end subroutine

    !> v%scalar => s (ifx 2024.2 refuses this pointer assignment inside the
    !> RANK (0) block of bind_argument).
    subroutine point_scalar(v, s)
        type(argument_ref), intent(inout) :: v
        class(*), intent(in), target      :: s

        v%scalar => s
    end subroutine

    !> The descriptor d of obj's type and the index i of its binding name,
    !> if it is a callable binding of the given kind that takes nargs
    !> arguments; st says why not otherwise.
    subroutine find_binding(obj, name, kind, nargs, d, i, st)
        class(*), intent(in)                         :: obj
        character(*), intent(in)                     :: name
        integer, intent(in)                          :: kind, nargs
        class(type_descriptor), pointer, intent(out) :: d
        integer, intent(out)                         :: i, st

        i = 0
        d => type_info(obj)
        if (.not. associated(d)) then
            st = META_UNKNOWN_TYPE
            return
        end if
        i = d%binding_index(name)
        if (i == 0) then
            st = META_UNKNOWN_BINDING
        else if (.not. d%bindings(i)%callable .or. d%bindings(i)%kind /= kind) then
            st = META_NOT_CALLABLE
        else if (nargs < d%bindings(i)%min_args .or. nargs > d%bindings(i)%max_args) then
            st = META_BAD_ARGUMENTS
        else
            st = META_OK
        end if
    end subroutine

    !> @endcond

    ! ------------------------------------------------------------------
    ! Values
    ! ------------------------------------------------------------------

    !> Returns some elements of a character array, `[a(i(1)), a(i(2)), ...]`.
    !!
    !! For gfortran, which mistakes a section of a deferred-length character
    !! array in the caller (see @ref metafor::set "set") but passes the whole
    !! array right: the elements are taken here.
    !!
    !! @param[in] a
    !!   The array, whole.
    !! @param[in] i
    !!   The subscripts, from 1, in any order.
    !! @return The elements, of the length of `a`.
    !!
    !! @ingroup group_runtime
    pure function character_elements(a, i) result(res)
        character(*), intent(in) :: a(:)
        integer, intent(in)      :: i(:)
        character(len(a))        :: res(size(i))
        !private
        integer :: k

        do k = 1, size(i)
            res(k) = a(i(k))
        end do
    end function

    !> Returns a short text for a value.
    !!
    !! @param[in] v
    !!   A @ref metafor::value_ref "value_ref", or any scalar.
    !! @return The value of a scalar of an intrinsic type, such as `2.5` or
    !!   `.true.`; `<type>` for a derived type, such as `<point_t>`; the
    !!   element type and the shape for an array, such as `real(3,2)`;
    !!   `(undefined)` for an undefined value.
    !!
    !! @ingroup group_runtime
    function value_text(v) result(s)
        class(*), intent(in)      :: v
        character(:), allocatable :: s

        select type (v)
        type is (value_ref)
            if (.not. v%defined) then
                s = '(undefined)'
                return
            end if
            select case (v%rank)
            case (0); s = scalar_text(v%scalar)
            case (1); s = element_name(v%r1) // dims(shape(v%r1))
            case (2); s = element_name(v%r2) // dims(shape(v%r2))
            case (3); s = element_name(v%r3) // dims(shape(v%r3))
            case (4); s = element_name(v%r4) // dims(shape(v%r4))
            case (5); s = element_name(v%r5) // dims(shape(v%r5))
            case (6); s = element_name(v%r6) // dims(shape(v%r6))
            case default; s = element_name(v%r7) // dims(shape(v%r7))
            end select
        class default
            s = scalar_text(v)
        end select
    contains
        function element_name(a) result(n)
            class(*), intent(in)      :: a(..)
            character(:), allocatable :: n

            select rank (a)
            rank(1); n = type_name(a(1))
            rank(2); n = type_name(a(1, 1))
            rank(3); n = type_name(a(1, 1, 1))
            rank(4); n = type_name(a(1, 1, 1, 1))
            rank(5); n = type_name(a(1, 1, 1, 1, 1))
            rank(6); n = type_name(a(1, 1, 1, 1, 1, 1))
            rank(7); n = type_name(a(1, 1, 1, 1, 1, 1, 1))
            rank default; n = '?'
            end select
            if (size(a) == 0) n = 'array'
        end function

        function dims(sh) result(t)
            integer, intent(in)       :: sh(:)
            character(:), allocatable :: t
            !private
            integer :: k

            t = '('
            do k = 1, size(sh)
                if (k > 1) t = t // ','
                t = t // itoa(sh(k))
            end do
            t = t // ')'
        end function
    end function

    !> @cond
    function scalar_text(x) result(s)
        class(*), intent(in)      :: x
        character(:), allocatable :: s
        !private
        character(64) :: buf

        select type (x)
        type is (integer(int8)); write(buf, '(i0)') x
        type is (integer(int16)); write(buf, '(i0)') x
        type is (integer(int32)); write(buf, '(i0)') x
        type is (integer(int64)); write(buf, '(i0)') x
        type is (real(real32)); write(buf, '(g0)') x
        type is (real(real64)); write(buf, '(g0)') x
        type is (complex(real32)); write(buf, '("(",g0,",",g0,")")') x
        type is (complex(real64)); write(buf, '("(",g0,",",g0,")")') x
        type is (logical); buf = merge('.true. ', '.false.', x)
        type is (character(*))
            s = x
            return
        class default
            s = '<' // type_name(x) // '>'
            return
        end select
        s = trim(buf)
    end function

    ! ------------------------------------------------------------------
    ! Descriptor defaults (overridden by the generated descriptors)
    ! ------------------------------------------------------------------

    function no_get_field(self, obj, i) result(v)
        class(type_descriptor), intent(in) :: self
        class(*), intent(in), target       :: obj
        integer, intent(in)                :: i
        type(value_ref)                    :: v
    end function

    subroutine no_set_field(self, obj, i, value, stat)
        class(type_descriptor), intent(in) :: self
        class(*), intent(inout), target    :: obj
        integer, intent(in)                :: i
        class(*), intent(in)               :: value(..)
        integer, intent(out)               :: stat

        stat = META_NOT_SETTABLE
    end subroutine

    subroutine no_point_element(self, obj, i, at, p)
        class(type_descriptor), intent(in)    :: self
        class(*), intent(in), target          :: obj
        integer, intent(in)                   :: i, at(:)
        class(*), pointer, intent(out)        :: p

        p => null()
    end subroutine

    !> Call binding i of obj with the arguments args (pointers to them, as
    !> bind_argument sets them); stat: META_OK, or META_BAD_ARGUMENTS when
    !> their types, kinds or ranks match no specific.
    subroutine no_invoke_binding(self, obj, i, args, stat)
        class(type_descriptor), intent(in) :: self
        class(*), intent(inout), target    :: obj
        integer, intent(in)                :: i
        type(argument_ref), intent(in)     :: args(:)
        integer, intent(out)               :: stat

        stat = META_NOT_CALLABLE
    end subroutine

    !> Evaluate function binding i of obj, as for invoke_binding.
    subroutine no_evaluate_binding(self, obj, i, args, res, stat)
        class(type_descriptor), intent(in) :: self
        class(*), intent(inout), target    :: obj
        integer, intent(in)                :: i
        type(argument_ref), intent(in)     :: args(:)
        type(call_result), intent(inout)   :: res
        integer, intent(out)               :: stat

        stat = META_NOT_CALLABLE
    end subroutine

    !> Create an object of the described type from args: through the custom
    !> constructor when one matches, else default-initialized when args is
    !> empty. The object goes to res%scalar.
    subroutine no_create_instance(self, args, res, stat)
        class(type_descriptor), intent(in) :: self
        type(argument_ref), intent(in)     :: args(:)
        type(call_result), intent(inout)   :: res
        integer, intent(out)               :: stat

        stat = META_NOT_CREATABLE
    end subroutine

    !> @endcond

    !> Returns the qualified name of the described type.
    !!
    !! @param[in] self
    !!   The descriptor.
    !! @return `module::type`.
    !!
    !! @ingroup group_runtime
    function descriptor_qualified_name(self) result(name)
        class(type_descriptor), intent(in) :: self
        character(:), allocatable          :: name

        name = self%module // '::' // self%name
    end function

    !> Returns the position of a field of the described type.
    !!
    !! @param[in] self
    !!   The descriptor.
    !! @param[in] name
    !!   The name of the field, in any case.
    !! @return Its index in `self%fields`, or 0 if none.
    !!
    !! @ingroup group_runtime
    integer function field_index(self, name) result(i)
        class(type_descriptor), intent(in) :: self
        character(*), intent(in)           :: name

        do i = 1, size(self%fields)
            if (self%fields(i)%name == lower(name)) return
        end do
        i = 0
    end function

    !> Returns the position of a binding of the described type.
    !!
    !! @param[in] self
    !!   The descriptor.
    !! @param[in] name
    !!   The name of the binding, in any case.
    !! @return Its index in `self%bindings`, or 0 if none.
    !!
    !! @ingroup group_runtime
    integer function binding_index(self, name) result(i)
        class(type_descriptor), intent(in) :: self
        character(*), intent(in)           :: name

        do i = 1, size(self%bindings)
            if (self%bindings(i)%name == lower(name)) return
        end do
        i = 0
    end function

    !> @cond
    ! ------------------------------------------------------------------

    !> Record the rank of a value returned by get_field, and whether it is
    !> associated.
    subroutine settle(v, rank)
        type(value_ref), intent(inout) :: v
        integer, intent(in)            :: rank

        v%rank = rank
        select case (rank)
        case (0); v%defined = associated(v%scalar)
        case (1); v%defined = associated(v%r1)
        case (2); v%defined = associated(v%r2)
        case (3); v%defined = associated(v%r3)
        case (4); v%defined = associated(v%r4)
        case (5); v%defined = associated(v%r5)
        case (6); v%defined = associated(v%r6)
        case (7); v%defined = associated(v%r7)
        case default; v%defined = .false.
        end select
    end subroutine

    subroutine ensure_registered()
        if (.not. allocated(table)) call register_types(table)
    end subroutine

    !> Return st in stat, or stop with a message if stat is absent.
    subroutine report(st, stat, what, name)
        integer, intent(in)            :: st
        integer, intent(out), optional :: stat
        character(*), intent(in)       :: what, name
        !private
        character(*), parameter :: messages(10) = [character(48) :: 'type not reflected', 'no such component', &
                'value of another type or rank', 'component cannot be set', 'no such binding', &
                'binding cannot be called so', 'not defined', &
                'arguments of another number, type, kind or rank', 'result variable of another rank', &
                'type cannot be created']

        if (present(stat)) then
            stat = st
        else if (st /= META_OK) then
            error stop 'metafor: ' // what // ' "' // name // '": ' // trim(messages(st))
        end if
    end subroutine

    pure function lower(s) result(t)
        character(*), intent(in) :: s
        character(len(s))        :: t
        !private
        integer :: i, c

        t = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) t(i:i) = achar(c + 32)
        end do
    end function

    pure function itoa(i) result(s)
        integer, intent(in)       :: i
        character(:), allocatable :: s
        !private
        character(16) :: buf

        write(buf, '(i0)') i
        s = trim(buf)
    end function
    !> @endcond

end module

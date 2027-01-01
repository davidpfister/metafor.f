! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_model_query Model queries
!! Selects entities of the semantic model with query strings.
!!
!! A query names an entity kind, `type`, `procedure` or `module`, followed
!! by filters in brackets, all of which must hold. The result is the list
!! of matching indices into `model%types`, `model%procs` or
!! `model%modules`.
!!
!! Features:
!! - for `type`: `name`, `module`, `parent` (the direct parent), `extends`
!!   (any ancestor, also one outside the model), `abstract` and `public`;
!! - for `procedure`: `name`, `module`, `kind` (`function`, `subroutine`)
!!   and `result` (the type name or intrinsic type word of the result).
!!   A body written `module procedure name` has the kind and the result of
!!   its interface, when that is in the model;
!! - for `module`: `name` and `kind` (`module`, `submodule`, `program`);
!! - values may be quoted, names compare in lower case, and booleans accept
!!   `true`, `.true.`, `yes` and `1`, or `false`, `.false.`, `no` and `0`;
!! - `parent`, `extends` and `result` take the name a type has where it is
!!   defined, not a USE rename; a type outside the model is known only by
!!   the name as written;
!! - fluent helpers for the common queries, such as @ref
!!   metafor_model_query::types_extending "types_extending".
!!
!! @par Design decisions
!! Queries are strings so that they can come from the command line or a
!! configuration file as easily as from code. Results are indices, in the
!! order of the model, which the caller uses with the model directly.
!!
!! @par Limitations
!! An unknown key, a boolean that is neither true nor false and a malformed
!! query match nothing rather than reporting an error. Filters are conjunctions only.
!!
!! @section model_query_examples Examples
!!
!! 1. Every derived type:
!! @code{.f90}
!!    ids = find(m, 'type')
!!    ...
!! @endcode
!!
!! 2. The public extensions of `shape_t`, by name:
!! @code{.f90}
!!    ids = find(m, 'type[extends=shape_t][public=true]')
!!    do i = 1, size(ids)
!!        print '(a)', m%qualified_name(ids(i))
!!    end do
!!    ...
!! @endcode
!!
!! 3. Functions returning `real`, and a module by quoted name:
!! @code{.f90}
!!    ids = find(m, 'procedure[result=real]')
!!    ids = find(m, "module[name='shapes']")
!!    ...
!! @endcode
!!
!! 4. The same with the fluent helpers, and a parsed query:
!! @code{.f90}
!!    ids = types_extending(m, 'shape_t')
!!    q = query_from_string('type[abstract=true]')
!!    print '(a,1x,i0)', q%entity, size(q%filters)     ! type 1
!!    ...
!! @endcode
module metafor_model_query
    use metafor_model
    implicit none
    private

    public :: reflect_query, filter
    public :: query_from_string, find
    public :: types, types_where_name, types_extending, procedures_where_name, &
            procedures_where_result, modules_where_name

    !> One filter of a query: `[key=value]`.
    !!
    !! The key is in lower case; the value is unquoted but otherwise as
    !! written.
    !!
    !! @section filter_examples Examples
    !! @code{.f90}
    !!    q = query_from_string("type[module='Shapes']")
    !!    print '(a,"=",a)', q%filters(1)%key, q%filters(1)%value   ! module=Shapes
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model_query
    type :: filter
        character(:), allocatable :: key, value !< The key and the value.
    end type

    !> A parsed query: an entity kind and its filters.
    !!
    !! @section reflect_query_examples Examples
    !! @code{.f90}
    !!    type(reflect_query) :: q
    !!
    !!    q = query_from_string('procedure[kind=function][module=shapes]')
    !!    print '(a)', q%entity                 ! procedure
    !!    print '(i0)', size(q%filters)         ! 2
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_model_query
    type :: reflect_query
        character(:), allocatable :: entity !< `type`, `procedure` or `module` in lower case; `''` when malformed.
        type(filter), allocatable :: filters(:) !< The filters, in order.
    end type

contains

    !> Parses a query string.
    !!
    !! @param[in] str
    !!   The query, such as `type[extends=shape_t]`.
    !! @return The parsed query; its entity is `''` when the string is
    !!   malformed (a filter without brackets or `=`).
    !!
    !! @ingroup group_model_query
    function query_from_string(str) result(q)
        character(*), intent(in) :: str
        type(reflect_query)      :: q
        !private
        character(:), allocatable :: rest
        type(filter), allocatable :: tmp(:)
        integer :: lb, rb, eq, n, k

        rest = trim(adjustl(str))
        allocate(q%filters(0))
        lb = index(rest, '[')
        if (lb == 0) then
            q%entity = lower(rest)
            return
        end if
        q%entity = lower(trim(rest(:lb - 1)))
        rest = rest(lb:)
        do while (len(rest) > 0)
            rb = index(rest, ']')
            eq = index(rest, '=')
            if (rest(1:1) /= '[' .or. rb == 0 .or. eq == 0 .or. eq > rb) then
                q%entity = ''
                return
            end if
            ! Grown by hand: gfortran double-frees the deferred-length
            ! components in [q%filters, filter(...)] built from ASSOCIATE names.
            n = size(q%filters)
            allocate(tmp(n + 1))
            do k = 1, n
                call move_alloc(q%filters(k)%key, tmp(k)%key)
                call move_alloc(q%filters(k)%value, tmp(k)%value)
            end do
            tmp(n + 1)%key = lower(trim(adjustl(rest(2:eq - 1))))
            tmp(n + 1)%value = unquote(rest(eq + 1:rb - 1))
            call move_alloc(tmp, q%filters)
            rest = trim(adjustl(rest(rb + 1:)))
        end do
    end function

    !> Returns the entities that match a query.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] str
    !!   The query string.
    !! @return The indices of the matching entities, in model order: into
    !!   `m%types`, `m%procs` or `m%modules` according to the entity kind.
    !!   Empty for an unknown entity kind or a malformed query.
    !!
    !! @ingroup group_model_query
    function find(m, str) result(ids)
        type(model), intent(in)   :: m
        character(*), intent(in)  :: str
        integer, allocatable      :: ids(:)
        !private
        type(reflect_query) :: q
        integer :: i

        q = query_from_string(str)
        allocate(ids(0))
        select case (q%entity)
        case ('type')
            do i = 1, m%n_types
                if (all_hold(i)) ids = [ids, i]
            end do
        case ('procedure')
            do i = 1, m%n_procs
                if (all_hold(i)) ids = [ids, i]
            end do
        case ('module')
            do i = 1, m%n_modules
                if (all_hold(i)) ids = [ids, i]
            end do
        end select
    contains
        logical function all_hold(i)
            integer, intent(in) :: i
            !private
            integer :: k

            all_hold = .true.
            do k = 1, size(q%filters)
                select case (q%entity)
                case ('type'); all_hold = type_holds(m, i, q%filters(k))
                case ('procedure'); all_hold = proc_holds(m, i, q%filters(k))
                case ('module'); all_hold = module_holds(m, i, q%filters(k))
                end select
                if (.not. all_hold) return
            end do
        end function
    end function

    !> @cond
    logical function type_holds(m, t, f) result(yes)
        type(model), intent(in)    :: m
        integer, intent(in)        :: t
        type(filter), intent(in)   :: f

        associate(ty => m%types(t))
            select case (f%key)
            case ('name'); yes = ty%name == lower(f%value)
            case ('module'); yes = m%modules(ty%module)%name == lower(f%value)
            case ('parent'); yes = ty%parent_name /= '' .and. parent_name(m, t) == lower(f%value)
            case ('extends'); yes = ty%parent_name /= '' .and. ancestor_named(m, t, lower(f%value))
            case ('abstract'); yes = bool_is(f%value, iand(ty%attrs, TYPEATTR_ABSTRACT) /= 0)
            case ('public'); yes = bool_is(f%value, ty%access == ACCESS_PUBLIC)
            case default; yes = .false.
            end select
        end associate
    end function

    logical function proc_holds(m, p, f) result(yes)
        type(model), intent(in)    :: m
        integer, intent(in)        :: p
        type(filter), intent(in)   :: f
        !private
        integer :: d

        d = declaration(m, p)
        associate(pr => m%procs(p))
            select case (f%key)
            case ('name'); yes = pr%name == lower(f%value)
            case ('module'); yes = m%modules(pr%module)%name == lower(f%value)
            case ('kind')
                select case (lower(f%value))
                case ('function'); yes = m%procs(d)%kind == PROCKIND_FUNCTION
                case ('subroutine'); yes = m%procs(d)%kind == PROCKIND_SUBROUTINE
                case default; yes = .false.
                end select
            case ('result')
                yes = .false.
                if (m%procs(d)%result /= 0) yes = result_word(m, m%vars(m%procs(d)%result)%ts) == lower(f%value)
            case default; yes = .false.
            end select
        end associate
    end function

    logical function module_holds(m, md, f) result(yes)
        type(model), intent(in)    :: m
        integer, intent(in)        :: md
        type(filter), intent(in)   :: f

        select case (f%key)
        case ('name'); yes = m%modules(md)%name == lower(f%value)
        case ('kind')
            select case (lower(f%value))
            case ('module'); yes = m%modules(md)%kind == UNIT_MODULE
            case ('submodule'); yes = m%modules(md)%kind == UNIT_SUBMODULE
            case ('program'); yes = m%modules(md)%kind == UNIT_PROGRAM
            case default; yes = .false.
            end select
        case default; yes = .false.
        end select
    end function

    !> @endcond

    ! ------------------------------------------------------------------
    ! Fluent helpers
    ! ------------------------------------------------------------------

    !> Returns every derived type.
    !!
    !! @param[in] m
    !!   The model.
    !! @return The indices `1` to `m%n_types`.
    !!
    !! @ingroup group_model_query
    function types(m) result(ids)
        type(model), intent(in)   :: m
        integer, allocatable      :: ids(:)
        !private
        integer :: i

        ids = [(i, i = 1, m%n_types)]
    end function

    !> Returns the types with a given name, in any module.
    !!
    !! Equivalent to `find(m, 'type[name=...]')`.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] name
    !!   The type name.
    !! @return The matching indices into `m%types`.
    !!
    !! @ingroup group_model_query
    function types_where_name(m, name) result(ids)
        type(model), intent(in)   :: m
        character(*), intent(in)  :: name
        integer, allocatable      :: ids(:)

        ids = find(m, 'type[name=' // name // ']')
    end function

    !> Returns the types that extend a given type, directly or not.
    !!
    !! Equivalent to `find(m, 'type[extends=...]')`. The type itself is not
    !! included.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] base
    !!   The name of the ancestor, which may be outside the model.
    !! @return The matching indices into `m%types`.
    !!
    !! @ingroup group_model_query
    function types_extending(m, base) result(ids)
        type(model), intent(in)   :: m
        character(*), intent(in)  :: base
        integer, allocatable      :: ids(:)

        ids = find(m, 'type[extends=' // base // ']')
    end function

    !> Returns the procedures with a given name.
    !!
    !! Equivalent to `find(m, 'procedure[name=...]')`.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] name
    !!   The procedure name.
    !! @return The matching indices into `m%procs`.
    !!
    !! @ingroup group_model_query
    function procedures_where_name(m, name) result(ids)
        type(model), intent(in)   :: m
        character(*), intent(in)  :: name
        integer, allocatable      :: ids(:)

        ids = find(m, 'procedure[name=' // name // ']')
    end function

    !> Returns the functions whose result has a given type.
    !!
    !! Equivalent to `find(m, 'procedure[result=...]')`.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] result_type
    !!   An intrinsic type word such as `real`, or a derived type name.
    !! @return The matching indices into `m%procs`.
    !!
    !! @ingroup group_model_query
    function procedures_where_result(m, result_type) result(ids)
        type(model), intent(in)   :: m
        character(*), intent(in)  :: result_type
        integer, allocatable      :: ids(:)

        ids = find(m, 'procedure[result=' // result_type // ']')
    end function

    !> Returns the program units with a given name.
    !!
    !! Equivalent to `find(m, 'module[name=...]')`.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[in] name
    !!   The unit name.
    !! @return The matching indices into `m%modules`.
    !!
    !! @ingroup group_model_query
    function modules_where_name(m, name) result(ids)
        type(model), intent(in)   :: m
        character(*), intent(in)  :: name
        integer, allocatable      :: ids(:)

        ids = find(m, 'module[name=' // name // ']')
    end function

    !> @cond
    ! ------------------------------------------------------------------
    ! Helpers
    ! ------------------------------------------------------------------

    !> The name of the parent of t: the resolved type's own name, else the
    !> EXTENDS name as written.
    function parent_name(m, t) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: t
        character(:), allocatable :: s

        if (m%types(t)%parent > 0) then
            s = m%types(m%types(t)%parent)%name
        else
            s = m%types(t)%parent_name
        end if
    end function

    !> Whether a proper ancestor of t is named name.
    logical function ancestor_named(m, t, name) result(yes)
        type(model), intent(in)   :: m
        integer, intent(in)       :: t
        character(*), intent(in)  :: name

        yes = .false.
        if (m%types(t)%parent > 0) then
            yes = m%extends_name(m%types(t)%parent, name)
        else
            yes = m%types(t)%parent_name == name
        end if
    end function

    !> The procedure that gives the kind and the result of p: for a body
    !> written MODULE PROCEDURE name, its interface in the same unit or the
    !> nearest host that has one; p itself otherwise, or when there is none.
    integer function declaration(m, p) result(d)
        type(model), intent(in)   :: m
        integer, intent(in)       :: p
        !private
        integer :: i, md, steps

        d = p
        if (m%procs(p)%kind /= PROCKIND_MODULE_PROCEDURE) return
        md = m%procs(p)%module
        do steps = 1, 64
            if (md == 0) return
            do i = m%modules(md)%first_proc, m%modules(md)%first_proc + m%modules(md)%n_proc - 1
                if (m%procs(i)%interface .and. iand(m%procs(i)%prefix, PREFIX_MODULE) /= 0 .and. &
                        m%procs(i)%name == m%procs(p)%name) then
                    d = i
                    return
                end if
            end do
            md = host_unit(m, md)
        end do
    end function

    !> The parent submodule or ancestor module of a submodule; 0 for another
    !> unit, or when the host is outside the model.
    integer function host_unit(m, md) result(host)
        type(model), intent(in)   :: m
        integer, intent(in)       :: md
        !private
        integer :: colon

        host = 0
        if (m%modules(md)%kind /= UNIT_SUBMODULE) return
        associate(parent => m%modules(md)%parent)
            colon = index(parent, ':')
            if (colon == 0) then
                host = m%find_module(parent, UNIT_MODULE)
                return
            end if
            ! Submodules of different modules may share a name: the ancestor
            ! module must be the same too.
            do host = 1, m%n_modules
                if (m%modules(host)%kind /= UNIT_SUBMODULE) cycle
                if (m%modules(host)%name /= parent(colon + 1:)) cycle
                if (index(m%modules(host)%parent // ':', parent(:colon)) == 1) return
            end do
        end associate
        host = 0
    end function

    !> The intrinsic type word of a function result, or its type name: the
    !> resolved type's own name, else the name as written.
    function result_word(m, ts) result(s)
        type(model), intent(in)      :: m
        type(typespec), intent(in)   :: ts
        character(:), allocatable    :: s

        select case (ts%base)
        case (TS_INTEGER); s = 'integer'
        case (TS_REAL); s = 'real'
        case (TS_COMPLEX); s = 'complex'
        case (TS_LOGICAL); s = 'logical'
        case (TS_CHARACTER); s = 'character'
        case (TS_TYPE, TS_CLASS, TS_PROCEDURE)
            if (ts%type_ref > 0) then
                s = m%types(ts%type_ref)%name
            else
                s = ts%name
            end if
        case default; s = ''
        end select
    end function

    !> Whether the boolean word v stands for actual; never for another word.
    logical function bool_is(v, actual) result(yes)
        character(*), intent(in) :: v
        logical, intent(in)      :: actual

        select case (lower(v))
        case ('true', '.true.', 'yes', '1'); yes = actual
        case ('false', '.false.', 'no', '0'); yes = .not. actual
        case default; yes = .false.
        end select
    end function

    function unquote(str) result(out)
        character(*), intent(in)  :: str
        character(:), allocatable :: out
        !private
        integer :: n

        out = trim(adjustl(str))
        n = len(out)
        if (n >= 2) then
            if ((out(1:1) == "'" .and. out(n:n) == "'") .or. (out(1:1) == '"' .and. out(n:n) == '"')) &
                    out = out(2:n - 1)
        end if
    end function

    pure function lower(s) result(t)
        character(*), intent(in)  :: s
        character(:), allocatable :: t
        !private
        integer :: i, c
        
        allocate(t, source = s)
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) t(i:i) = achar(c + 32)
        end do
    end function
    !> @endcond

end module

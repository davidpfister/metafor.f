! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_model_builder Model builder
!! Fills the semantic model from syntax trees.
!!
!! Building takes two steps. @ref metafor_model_builder::build_file
!! "build_file" adds the program units of one parsed file to the model;
!! @ref metafor_model_builder::resolve_model "resolve_model", called once
!! all files are added, links the names that refer across files.
!!
!! Features:
!! - records modules, submodules and main programs with their USE and
!!   access statements, derived types, variables, procedures, interface
!!   bodies, generics and enumerations;
!! - works out the accessibility of every entity: its attribute, else a
!!   PUBLIC or PRIVATE statement naming it, else the module default;
!!   components and bindings follow a PRIVATE statement in their type;
!! - resolves the module a USE names, the parent of each extended type and
!!   the derived type of each declaration, through ONLY lists, renames,
!!   re-exports and submodule hosts.
!!
!! @par Design decisions
!! The model keeps text, not node ids, so the syntax tree of a file can be
!! dropped (see @ref metafor_ast::reset_nodes "reset_nodes") once the file
!! is built. Resolution is a separate step because a type may extend a type
!! of a file read later; it can run again after more files are added.
!!
!! @par Limitations
!! Lookups through chains of USE statements stop at a depth of 32, which
!! only cycles or broken code reach. A name that cannot be resolved, such
!! as a type from a module outside the model, is left at 0.
!!
!! @section model_builder_examples Examples
!!
!! 1. Build the model of several files:
!! @code{.f90}
!!    type(model) :: m
!!
!!    spec_only = .true.
!!    do k = 1, files%n
!!        call build_file(m, parse_file(files%get(k)), files%get(k))
!!        call reset_nodes()                 ! the tree is no longer needed
!!    end do
!!    call resolve_model(m)
!!    ...
!! @endcode
!!
!! 2. Add a file to a model already resolved:
!! @code{.f90}
!!    call build_file(m, parse_file('extra.f90'), 'extra.f90')
!!    call resolve_model(m)                  ! links the new names too
!!    ...
!! @endcode
module metafor_model_builder
    use iso_fortran_env, only: int64
    use metafor_ast
    use metafor_ast_text, only: expr_text, &
            shape_text, &
            shape_rank, &
            list_text
    use metafor_model
    implicit none
    private
    public :: build_file, resolve_model

    ! Lookups through USE chains stop at this depth (cycles, bad code).
    integer, parameter :: MAX_DEPTH = 32

contains

    !> Adds the program units of a parsed file to the model.
    !!
    !! Modules, submodules and main programs are recorded with everything
    !! they declare, and the accessibility of their entities is settled.
    !! External procedures and block data are ignored. Names that refer to
    !! other units stay unresolved until @ref
    !! metafor_model_builder::resolve_model "resolve_model".
    !!
    !! @param[inout] m
    !!   The model.
    !! @param[in] root
    !!   The `N_FILE` node of the file; nothing is done for 0 or less.
    !! @param[in] file
    !!   The path of the file, stored in each unit.
    !!
    !! @ingroup group_model_builder
    subroutine build_file(m, root, file)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: root
        character(*), intent(in)     :: file
        !private
        integer :: i, u

        if (root <= 0) return
        do i = 1, nkids(root)
            u = kid(root, i)
            select case (nodes(u)%kind)
            case (N_MODULE)
                call build_unit(m, u, UNIT_MODULE, file)
            case (N_SUBMODULE)
                call build_unit(m, u, UNIT_SUBMODULE, file)
            case (N_PROGRAM)
                call build_unit(m, u, UNIT_PROGRAM, file)
            end select
        end do
    end subroutine

    !> @cond
    ! ------------------------------------------------------------------
    ! Building
    ! ------------------------------------------------------------------

    subroutine build_unit(m, u, kind, file)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: u, kind
        character(*), intent(in)     :: file
        !private
        integer :: md, i, j, k, g, p, ignored
        character(:), allocatable :: parent

        md = m%new_module()
        m%modules(md)%name = nodes(u)%name
        m%modules(md)%file = file
        m%modules(md)%line = nodes(u)%line
        m%modules(md)%kind = kind
        if (kind == UNIT_SUBMODULE) then
            parent = ''
            if (nodes(u)%a /= 0) parent = nodes(nodes(u)%a)%name
            if (nodes(u)%b /= 0) parent = parent // ':' // nodes(nodes(u)%b)%name
            m%modules(md)%parent = parent
        end if

        ! USE statements
        m%modules(md)%first_use = m%n_uses + 1
        do i = 1, nkids(u)
            k = kid(u, i)
            if (nodes(k)%kind == N_USE) call add_use(m, k, OWNER_MODULE, md)
        end do
        m%modules(md)%n_use = m%n_uses - m%modules(md)%first_use + 1

        ! PUBLIC and PRIVATE statements
        m%modules(md)%first_access = m%n_accesses + 1
        do i = 1, nkids(u)
            k = kid(u, i)
            if (nodes(k)%kind /= N_ACCESS) cycle
            if (nodes(k)%nk == 0) then
                m%modules(md)%default_access = merge(ACCESS_PRIVATE, ACCESS_PUBLIC, nodes(k)%ival == 1)
            else
                do j = 1, nodes(k)%nk
                    ignored = m%new_access(nodes(kid(k, j))%name, &
                            merge(ACCESS_PRIVATE, ACCESS_PUBLIC, nodes(k)%ival == 1))
                end do
            end if
        end do
        m%modules(md)%n_access = m%n_accesses - m%modules(md)%first_access + 1

        ! Derived types
        m%modules(md)%first_type = m%n_types + 1
        do i = 1, nkids(u)
            k = kid(u, i)
            if (nodes(k)%kind == N_TYPEDEF) call build_type(m, md, k)
        end do
        m%modules(md)%n_type = m%n_types - m%modules(md)%first_type + 1

        ! Variables and named constants
        m%modules(md)%first_var = m%n_vars + 1
        do i = 1, nkids(u)
            k = kid(u, i)
            if (nodes(k)%kind /= N_DECL) cycle
            do j = 1, nodes(k)%nk
                ignored = make_var(m, k, kid(k, j), OWNER_MODULE, md, ROLE_VARIABLE)
            end do
        end do
        m%modules(md)%n_var = m%n_vars - m%modules(md)%first_var + 1

        ! Enumerations
        m%modules(md)%first_enum = m%n_enums + 1
        do i = 1, nkids(u)
            k = kid(u, i)
            if (nodes(k)%kind == N_ENUM) call build_enum(m, md, k)
        end do
        m%modules(md)%n_enum = m%n_enums - m%modules(md)%first_enum + 1

        ! Generic interfaces, interface bodies, then contained procedures
        m%modules(md)%first_generic = m%n_generics + 1
        m%modules(md)%first_proc = m%n_procs + 1
        do i = 1, nkids(u)
            k = kid(u, i)
            if (nodes(k)%kind /= N_INTERFACE) cycle
            select case (nodes(k)%op)
            case (IFACE_ABSTRACT)
                do j = 1, nodes(k)%nk
                    if (nodes(kid(k, j))%kind == N_FUNCTION) &
                            p = build_proc(m, md, kid(k, j), is_iface=.true., is_abstract=.true., generic='')
                end do
            case (IFACE_GENERIC_STMT)
                g = add_generic(m, md, k)
                m%generics(g)%access = access_of(nodes(k)%ival)
            case default
                if (nodes(k)%name /= '') g = add_generic(m, md, k)
                do j = 1, nodes(k)%nk
                    if (nodes(kid(k, j))%kind == N_FUNCTION) &
                            p = build_proc(m, md, kid(k, j), is_iface=.true., is_abstract=.false., &
                            generic=nodes(k)%name)
                end do
            end select
        end do
        do i = 1, nkids(u)
            k = kid(u, i)
            if (nodes(k)%kind == N_FUNCTION) then
                p = build_proc(m, md, k, is_iface=.false., is_abstract=.false., generic='')
            else if (nodes(k)%kind == N_CONTAINS) then
                do j = 1, nodes(k)%nk
                    if (nodes(kid(k, j))%kind == N_FUNCTION) &
                            p = build_proc(m, md, kid(k, j), is_iface=.false., is_abstract=.false., generic='')
                end do
            end if
        end do
        m%modules(md)%n_generic = m%n_generics - m%modules(md)%first_generic + 1
        m%modules(md)%n_proc = m%n_procs - m%modules(md)%first_proc + 1

        call settle_access(m, md)
    end subroutine

    !> A USE statement k of a module or procedure.
    subroutine add_use(m, k, owner_kind, owner)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: k, owner_kind, owner
        !private
        integer :: us, j, it, ignored

        us = m%new_use()
        m%uses(us)%name = nodes(k)%name
        m%uses(us)%owner_kind = owner_kind
        m%uses(us)%owner = owner
        m%uses(us)%intrinsic = nodes(k)%op == 1
        m%uses(us)%only = nodes(k)%ival == 1
        m%uses(us)%first_rename = m%n_renames + 1
        do j = 1, nodes(k)%nk
            it = kid(k, j)
            if (nodes(it)%a /= 0) then
                ignored = m%new_rename(nodes(it)%name, nodes(nodes(it)%a)%name)
            else
                ignored = m%new_rename(nodes(it)%name, nodes(it)%name)
            end if
        end do
        m%uses(us)%n_rename = m%n_renames - m%uses(us)%first_rename + 1
    end subroutine

    !> A C enumeration or an enumeration type k.
    subroutine build_enum(m, md, k)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: md, k
        !private
        integer :: en, j, v, e
        character(:), allocatable :: name

        en = m%new_enum()
        name = nodes(k)%name
        m%enums(en)%name = name
        m%enums(en)%module = md
        m%enums(en)%line = nodes(k)%line
        m%enums(en)%bind_c = nodes(k)%op == 0
        if (nodes(k)%op == 1) m%enums(en)%access = access_of(nodes(k)%ival)
        m%enums(en)%first_value = m%n_vars + 1
        do j = 1, nodes(k)%nk
            e = kid(k, j)
            if (nodes(e)%kind /= N_ENTITY) cycle
            v = m%new_var()
            m%vars(v)%name = nodes(e)%name
            m%vars(v)%owner_kind = OWNER_ENUM
            m%vars(v)%owner = en
            m%vars(v)%role = ROLE_ENUMERATOR
            m%vars(v)%line = nodes(e)%line
            m%vars(v)%attrs = ATTR_PARAMETER
            if (nodes(k)%op == 0) then
                m%vars(v)%ts%base = TS_INTEGER
                m%vars(v)%ts%kind = 'c_int'
            else
                m%vars(v)%ts%base = TS_TYPE
                m%vars(v)%ts%name = name
            end if
            if (nodes(e)%a /= 0) m%vars(v)%init = expr_text(nodes(e)%a)
        end do
        m%enums(en)%n_value = m%n_vars - m%enums(en)%first_value + 1
    end subroutine

    !> A generic interface or GENERIC statement k with its specific names.
    integer function add_generic(m, md, k) result(g)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: md, k
        !private
        integer :: j, c, ignored

        g = m%new_generic()
        m%generics(g)%name = nodes(k)%name
        m%generics(g)%module = md
        m%generics(g)%line = nodes(k)%line
        m%generics(g)%first_target = m%n_names + 1
        do j = 1, nodes(k)%nk
            c = kid(k, j)
            if (nodes(c)%kind == N_NAME .or. nodes(c)%kind == N_FUNCTION) ignored = m%new_name(nodes(c)%name)
        end do
        m%generics(g)%n_target = m%n_names - m%generics(g)%first_target + 1
    end function

    subroutine build_type(m, md, td)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: md, td
        !private
        integer :: t, i, j, k, d, e, ignored
        logical :: found

        t = m%new_type()
        m%types(t)%name = nodes(td)%name
        m%types(t)%module = md
        m%types(t)%line = nodes(td)%line
        if (nodes(td)%a /= 0) m%types(t)%parent_name = nodes(nodes(td)%a)%name
        m%types(t)%attrs = nodes(td)%op
        if (nodes(td)%ival == 1) m%types(t)%access = ACCESS_PRIVATE
        if (nodes(td)%ival == 2) m%types(t)%access = ACCESS_PUBLIC
        m%types(t)%private_components = nodes(td)%c == 1
        m%types(t)%private_bindings = nodes(td)%d == 1

        ! Type parameters, in the order of the type's parameter list
        m%types(t)%first_param = m%n_vars + 1
        if (nodes(td)%b /= 0) then
            do i = 1, nodes(nodes(td)%b)%nk
                associate(pname => nodes(kid(nodes(td)%b, i))%name)
                    found = .false.
                    do j = 1, nodes(td)%nk
                        d = kid(td, j)
                        if (nodes(d)%kind /= N_DECL .or. .not. is_type_param(d)) cycle
                        do k = 1, nodes(d)%nk
                            e = kid(d, k)
                            if (nodes(e)%name == pname) then
                                ignored = make_var(m, d, e, OWNER_TYPE, t, ROLE_TYPE_PARAM)
                                found = .true.
                                exit
                            end if
                        end do
                        if (found) exit
                    end do
                    if (.not. found) then
                        ! Not declared (invalid code): an integer parameter.
                        e = m%new_var()
                        m%vars(e)%name = pname
                        m%vars(e)%owner_kind = OWNER_TYPE
                        m%vars(e)%owner = t
                        m%vars(e)%role = ROLE_TYPE_PARAM
                        m%vars(e)%ts%base = TS_INTEGER
                    end if
                end associate
            end do
        end if
        m%types(t)%n_param = m%n_vars - m%types(t)%first_param + 1

        ! Components
        m%types(t)%first_comp = m%n_vars + 1
        do j = 1, nodes(td)%nk
            d = kid(td, j)
            if (nodes(d)%kind /= N_DECL .or. is_type_param(d)) cycle
            do k = 1, nodes(d)%nk
                ignored = make_var(m, d, kid(d, k), OWNER_TYPE, t, ROLE_COMPONENT)
            end do
        end do
        m%types(t)%n_comp = m%n_vars - m%types(t)%first_comp + 1

        ! Type-bound procedures
        m%types(t)%first_binding = m%n_bindings + 1
        do j = 1, nodes(td)%nk
            if (nodes(kid(td, j))%kind == N_BINDING) call build_binding(m, t, kid(td, j))
        end do
        m%types(t)%n_binding = m%n_bindings - m%types(t)%first_binding + 1
    end subroutine

    logical function is_type_param(d)
        integer, intent(in) :: d

        is_type_param = iand(nodes(d)%ival, int(DECL_KIND + DECL_LEN, int64)) /= 0
    end function

    subroutine build_binding(m, t, b)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: t, b
        !private
        integer :: bi, j, ignored
        integer(int64) :: iv

        bi = m%new_binding()
        m%bindings(bi)%owner = t
        m%bindings(bi)%line = nodes(b)%line
        iv = nodes(b)%ival
        if (iand(iv, int(BIND_GENERIC, kind(iv))) /= 0 .or. iand(iv, int(BIND_FINAL, kind(iv))) /= 0) then
            if (iand(iv, int(BIND_GENERIC, kind(iv))) /= 0) then
                m%bindings(bi)%kind = BINDING_GENERIC
                m%bindings(bi)%name = nodes(b)%name
            else
                m%bindings(bi)%kind = BINDING_FINAL
            end if
            m%bindings(bi)%first_target = m%n_names + 1
            do j = 1, nodes(b)%nk
                ignored = m%new_name(nodes(kid(b, j))%name)
            end do
            m%bindings(bi)%n_target = m%n_names - m%bindings(bi)%first_target + 1
        else
            m%bindings(bi)%kind = BINDING_SPECIFIC
            m%bindings(bi)%name = nodes(b)%name
            if (iand(iv, int(BIND_DEFERRED, kind(iv))) /= 0) then
                m%bindings(bi)%attrs = ior(m%bindings(bi)%attrs, BATTR_DEFERRED)
                if (nodes(b)%c /= 0) m%bindings(bi)%interface = nodes(nodes(b)%c)%name
            else if (nodes(b)%a /= 0) then
                m%bindings(bi)%procedure = nodes(nodes(b)%a)%name
            else
                m%bindings(bi)%procedure = nodes(b)%name
            end if
        end if
        if (nodes(b)%b /= 0) m%bindings(bi)%pass = nodes(nodes(b)%b)%name
        if (iand(iv, int(BIND_NOPASS, kind(iv))) /= 0) &
                m%bindings(bi)%attrs = ior(m%bindings(bi)%attrs, BATTR_NOPASS)
        if (iand(iv, int(BIND_NON_OVERRIDABLE, kind(iv))) /= 0) &
                m%bindings(bi)%attrs = ior(m%bindings(bi)%attrs, BATTR_NON_OVERRIDABLE)
        if (iand(iv, int(BIND_PRIVATE, kind(iv))) /= 0) m%bindings(bi)%access = ACCESS_PRIVATE
        if (iand(iv, int(BIND_PUBLIC, kind(iv))) /= 0) m%bindings(bi)%access = ACCESS_PUBLIC
    end subroutine

    !> A procedure (or interface body) f of unit md: its USE statements,
    !> dummy arguments in order, and function result.
    integer function build_proc(m, md, f, is_iface, is_abstract, generic) result(p)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: md, f
        logical, intent(in)          :: is_iface, is_abstract
        character(*), intent(in)     :: generic
        !private
        integer :: i, k, d, e, v, args
        character(:), allocatable :: g, rname

        g = generic
        p = m%new_proc()
        m%procs(p)%name = nodes(f)%name
        m%procs(p)%module = md
        m%procs(p)%line = nodes(f)%line
        m%procs(p)%prefix = int(nodes(f)%ival)
        select case (nodes(f)%op)
        case (PROC_FUNCTION); m%procs(p)%kind = PROCKIND_FUNCTION
        case (PROC_SUBROUTINE); m%procs(p)%kind = PROCKIND_SUBROUTINE
        case default; m%procs(p)%kind = PROCKIND_MODULE_PROCEDURE
        end select
        m%procs(p)%interface = is_iface
        m%procs(p)%abstract = is_abstract
        m%procs(p)%generic = g
        if (nodes(f)%e /= 0) then
            m%procs(p)%bind_c = .true.
            m%procs(p)%bind_name = expr_text(nodes(nodes(f)%e)%a)
        end if

        m%procs(p)%first_use = m%n_uses + 1
        do i = 1, nkids(f)
            k = kid(f, i)
            if (nodes(k)%kind == N_USE) call add_use(m, k, OWNER_PROC, p)
        end do
        m%procs(p)%n_use = m%n_uses - m%procs(p)%first_use + 1

        m%procs(p)%first_arg = m%n_vars + 1
        args = nodes(f)%a
        if (args /= 0) then
            do i = 1, nodes(args)%nk
                associate(aname => nodes(kid(args, i))%name)
                    call find_entity(f, aname, d, e)
                    if (e /= 0) then
                        v = make_var(m, d, e, OWNER_PROC, p, ROLE_DUMMY)
                    else if (has_interface_body(f, aname)) then
                        ! A dummy procedure with an interface body.
                        v = m%new_var()
                        m%vars(v)%name = aname
                        m%vars(v)%owner_kind = OWNER_PROC
                        m%vars(v)%owner = p
                        m%vars(v)%role = ROLE_DUMMY
                        m%vars(v)%line = nodes(f)%line
                        m%vars(v)%ts%base = TS_PROCEDURE
                    else
                        ! Implicitly typed, or '*' for an alternate return.
                        v = m%new_var()
                        m%vars(v)%name = aname
                        m%vars(v)%owner_kind = OWNER_PROC
                        m%vars(v)%owner = p
                        m%vars(v)%role = ROLE_DUMMY
                        m%vars(v)%line = nodes(f)%line
                    end if
                end associate
            end do
        end if
        m%procs(p)%n_arg = m%n_vars - m%procs(p)%first_arg + 1

        if (nodes(f)%op == PROC_FUNCTION) then
            rname = nodes(f)%name
            if (nodes(f)%b /= 0) rname = nodes(nodes(f)%b)%name
            call find_entity(f, rname, d, e)
            if (e /= 0) then
                v = make_var(m, d, e, OWNER_PROC, p, ROLE_RESULT)
            else
                v = m%new_var()
                m%vars(v)%name = rname
                m%vars(v)%owner_kind = OWNER_PROC
                m%vars(v)%owner = p
                m%vars(v)%role = ROLE_RESULT
                m%vars(v)%line = nodes(f)%line
                if (nodes(f)%c /= 0) call prefix_typespec(m%vars(v)%ts, f)
            end if
            m%procs(p)%result = v
        end if
    end function

    !> Whether an interface block among the statements of unit f has a body
    !> named name.
    logical function has_interface_body(f, name) result(yes)
        integer, intent(in)      :: f
        character(*), intent(in) :: name
        !private
        integer :: i, j, k

        yes = .false.
        do i = 1, nkids(f)
            k = kid(f, i)
            if (nodes(k)%kind /= N_INTERFACE) cycle
            do j = 1, nodes(k)%nk
                if (nodes(kid(k, j))%kind == N_FUNCTION .and. nodes(kid(k, j))%name == name) then
                    yes = .true.
                    return
                end if
            end do
        end do
    end function

    !> The declaration d and entity e of name among the statements of unit
    !> f (0, 0 when not declared).
    subroutine find_entity(f, name, d, e)
        integer, intent(in)      :: f
        character(*), intent(in) :: name
        integer, intent(out)     :: d, e
        !private
        integer :: i, j

        do i = 1, nkids(f)
            d = kid(f, i)
            if (nodes(d)%kind /= N_DECL) cycle
            do j = 1, nodes(d)%nk
                e = kid(d, j)
                if (nodes(e)%name == name) return
            end do
        end do
        d = 0
        e = 0
    end subroutine

    !> A var for entity e of declaration d.
    integer function make_var(m, d, e, owner_kind, owner, role) result(v)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: d, e, owner_kind, owner, role
        !private
        integer :: sh
        integer(int64) :: iv

        v = m%new_var()
        iv = nodes(d)%ival
        associate(x => m%vars(v))
            x%name = nodes(e)%name
            x%owner_kind = owner_kind
            x%owner = owner
            x%role = role
            x%line = nodes(e)%line
            call decl_typespec(x%ts, d)
            x%attrs = attrs_of(iv)
            if (iand(iv, int(DECL_INTENT_IN, kind(iv))) /= 0) x%intent = INTENT_IN
            if (iand(iv, int(DECL_INTENT_OUT, kind(iv))) /= 0) x%intent = INTENT_OUT
            if (iand(iv, int(DECL_INTENT_INOUT, kind(iv))) /= 0) x%intent = INTENT_INOUT
            if (iand(iv, int(DECL_PUBLIC, kind(iv))) /= 0) x%access = ACCESS_PUBLIC
            if (iand(iv, int(DECL_PRIVATE, kind(iv))) /= 0) x%access = ACCESS_PRIVATE
            sh = nodes(e)%b
            if (sh == 0) sh = nodes(d)%b
            x%rank = shape_rank(sh)
            x%shape = shape_text(sh)
            sh = nodes(e)%c
            if (sh == 0) sh = nodes(d)%d
            x%corank = shape_rank(sh)
            x%coshape = shape_text(sh)
            if (x%ts%base == TS_CHARACTER) then
                ! A length for this entity (name*n) overrides the declaration's.
                if (nodes(e)%op == DECL_LEN_STAR) x%ts%len = '*'
                if (nodes(e)%op == DECL_LEN_COLON) x%ts%len = ':'
                if (nodes(e)%d /= 0) x%ts%len = expr_text(nodes(e)%d)
            end if
            if (nodes(e)%a /= 0) then
                x%init = expr_text(nodes(e)%a)
                x%pointer_init = nodes(e)%ival == 1
            end if
            if (nodes(d)%f /= 0) x%pass = nodes(nodes(d)%f)%name
            if (nodes(d)%e /= 0) x%bind_name = expr_text(nodes(nodes(d)%e)%a)
        end associate
    end function

    !> The model attribute bits for N_DECL attribute bits iv.
    integer function attrs_of(iv) result(a)
        integer(int64), intent(in) :: iv

        a = 0
        call map(DECL_PARAMETER, ATTR_PARAMETER)
        call map(DECL_ALLOCATABLE, ATTR_ALLOCATABLE)
        call map(DECL_POINTER, ATTR_POINTER)
        call map(DECL_TARGET, ATTR_TARGET)
        call map(DECL_OPTIONAL, ATTR_OPTIONAL)
        call map(DECL_SAVE, ATTR_SAVE)
        call map(DECL_PROTECTED, ATTR_PROTECTED)
        call map(DECL_VALUE, ATTR_VALUE)
        call map(DECL_VOLATILE, ATTR_VOLATILE)
        call map(DECL_ASYNCHRONOUS, ATTR_ASYNCHRONOUS)
        call map(DECL_CONTIGUOUS, ATTR_CONTIGUOUS)
        call map(DECL_BIND_C, ATTR_BIND_C)
        call map(DECL_NOPASS, ATTR_NOPASS)
        call map(DECL_PASS, ATTR_PASS)
        call map(DECL_EXTERNAL, ATTR_EXTERNAL)
        call map(DECL_INTRINSIC, ATTR_INTRINSIC)
        call map(DECL_KIND, ATTR_KIND)
        call map(DECL_LEN, ATTR_LEN)
    contains
        subroutine map(from, to)
            integer, intent(in) :: from, to

            if (iand(iv, int(from, kind(iv))) /= 0) a = ior(a, to)
        end subroutine
    end function

    !> The declared type of N_DECL d.
    subroutine decl_typespec(ts, d)
        type(typespec), intent(inout)   :: ts
        integer, intent(in)             :: d
        !private
        integer(int64) :: iv

        iv = nodes(d)%ival
        ts%kind = kind_text(nodes(d)%a)
        select case (nodes(d)%op)
        case (BASE_INTEGER); ts%base = TS_INTEGER
        case (BASE_REAL); ts%base = TS_REAL
        case (BASE_LOGICAL); ts%base = TS_LOGICAL
        case (BASE_COMPLEX); ts%base = TS_COMPLEX
        case (BASE_DOUBLE)
            ts%base = TS_REAL
            ts%kind = 'kind(1.0d0)'
        case (BASE_DCOMPLEX)
            ts%base = TS_COMPLEX
            ts%kind = 'kind(1.0d0)'
        case (BASE_CHARACTER)
            ts%base = TS_CHARACTER
            if (iand(iv, int(DECL_LEN_STAR, kind(iv))) /= 0) then
                ts%len = '*'
            else if (iand(iv, int(DECL_LEN_COLON, kind(iv))) /= 0) then
                ts%len = ':'
            else
                ts%len = expr_text(nodes(d)%c)
            end if
        case (BASE_DERIVED)
            ts%base = merge(TS_CLASS, TS_TYPE, iand(iv, int(DECL_CLASS, kind(iv))) /= 0)
            ts%name = nodes(d)%name
            ts%kind = ''
            if (nodes(d)%a /= 0) ts%params = list_text(nodes(d)%a)
        case (BASE_PROCEDURE)
            ts%base = TS_PROCEDURE
            ts%name = nodes(d)%name
            ts%kind = ''
        case default
            ts%base = TS_NONE
        end select
    end subroutine

    !> The result type given in the prefix of function f.
    subroutine prefix_typespec(ts, f)
        type(typespec), intent(inout)   :: ts
        integer, intent(in)             :: f
        !private
        integer :: t

        t = nodes(f)%d
        select case (nodes(f)%c)
        case (BASE_INTEGER); ts%base = TS_INTEGER
        case (BASE_REAL); ts%base = TS_REAL
        case (BASE_LOGICAL); ts%base = TS_LOGICAL
        case (BASE_COMPLEX); ts%base = TS_COMPLEX
        case (BASE_DOUBLE, BASE_DCOMPLEX)
            ts%base = merge(TS_REAL, TS_COMPLEX, nodes(f)%c == BASE_DOUBLE)
            ts%kind = 'kind(1.0d0)'
            return
        case (BASE_CHARACTER)
            ts%base = TS_CHARACTER
            if (t /= 0) then
                ts%kind = kind_text(nodes(t)%a)
                if (nodes(t)%ival == DECL_LEN_STAR) then
                    ts%len = '*'
                else if (nodes(t)%ival == DECL_LEN_COLON) then
                    ts%len = ':'
                else
                    ts%len = expr_text(nodes(t)%b)
                end if
            end if
            return
        case (BASE_DERIVED)
            ts%base = TS_TYPE
            if (t /= 0) then
                if (nodes(t)%op == 1) ts%base = TS_CLASS
                ts%name = nodes(t)%name
                if (nodes(t)%a /= 0) ts%params = list_text(nodes(t)%a)
            end if
            return
        case default
            return
        end select
        ts%kind = kind_text(t)
    end subroutine

    !> A kind selector as text, without a KIND= keyword.
    function kind_text(k) result(s)
        integer, intent(in)       :: k
        character(:), allocatable :: s

        s = ''
        if (k <= 0) return
        if (nodes(k)%kind == N_KWARG) then
            s = expr_text(nodes(k)%a)
        else
            s = expr_text(k)
        end if
    end function

    integer function access_of(ival)
        integer(int64), intent(in) :: ival

        access_of = ACCESS_DEFAULT
        if (iand(ival, int(DECL_PUBLIC, kind(ival))) /= 0) access_of = ACCESS_PUBLIC
        if (iand(ival, int(DECL_PRIVATE, kind(ival))) /= 0) access_of = ACCESS_PRIVATE
    end function

    !> Give every entity of unit md its accessibility: an attribute, else a
    !> PUBLIC or PRIVATE statement naming it, else the module default. In a
    !> submodule or program nothing can be reached by USE. Components and
    !> bindings default to PUBLIC unless PRIVATE appears in their type.
    subroutine settle_access(m, md)
        type(model), intent(inout)   :: m
        integer, intent(in)          :: md
        !private
        integer :: i, j
        logical :: reachable

        reachable = m%modules(md)%kind == UNIT_MODULE
        associate(u => m%modules(md))
            do i = u%first_type, u%first_type + u%n_type - 1
                associate(t => m%types(i))
                    t%access = settled(t%access, t%name)
                    do j = t%first_param, t%first_param + t%n_param - 1
                        m%vars(j)%access = ACCESS_PUBLIC
                    end do
                    do j = t%first_comp, t%first_comp + t%n_comp - 1
                        if (m%vars(j)%access == ACCESS_DEFAULT) &
                                m%vars(j)%access = merge(ACCESS_PRIVATE, ACCESS_PUBLIC, t%private_components)
                    end do
                    do j = t%first_binding, t%first_binding + t%n_binding - 1
                        if (m%bindings(j)%access == ACCESS_DEFAULT) &
                                m%bindings(j)%access = merge(ACCESS_PRIVATE, ACCESS_PUBLIC, t%private_bindings)
                    end do
                end associate
            end do
            do i = u%first_var, u%first_var + u%n_var - 1
                m%vars(i)%access = settled(m%vars(i)%access, m%vars(i)%name)
            end do
            do i = u%first_proc, u%first_proc + u%n_proc - 1
                m%procs(i)%access = settled(m%procs(i)%access, m%procs(i)%name)
            end do
            do i = u%first_generic, u%first_generic + u%n_generic - 1
                m%generics(i)%access = settled(m%generics(i)%access, m%generics(i)%name)
            end do
            do i = u%first_enum, u%first_enum + u%n_enum - 1
                associate(en => m%enums(i))
                    if (en%name /= '') then
                        en%access = settled(en%access, en%name)
                    else
                        en%access = settled(ACCESS_DEFAULT, '')
                    end if
                    do j = en%first_value, en%first_value + en%n_value - 1
                        m%vars(j)%access = settled(m%vars(j)%access, m%vars(j)%name)
                    end do
                end associate
            end do
        end associate
    contains
        integer function settled(given, name) result(a)
            integer, intent(in)      :: given
            character(*), intent(in) :: name

            if (.not. reachable) then
                a = ACCESS_PRIVATE
                return
            end if
            a = given
            if (a == ACCESS_DEFAULT) a = listed_access(m, md, name)
            if (a == ACCESS_DEFAULT) a = m%modules(md)%default_access
        end function
    end subroutine

    !> The access given to name by a PUBLIC or PRIVATE statement of unit md
    !> (the last one), or ACCESS_DEFAULT.
    integer function listed_access(m, md, name) result(a)
        type(model), intent(in)   :: m
        integer, intent(in)       :: md
        character(*), intent(in)  :: name
        !private
        integer :: i

        a = ACCESS_DEFAULT
        do i = m%modules(md)%first_access, m%modules(md)%first_access + m%modules(md)%n_access - 1
            if (m%accesses(i)%name == name) a = m%accesses(i)%access
        end do
    end function

    !> @endcond

    ! ------------------------------------------------------------------
    ! Resolution across files
    ! ------------------------------------------------------------------

    !> Links the names that refer across files.
    !!
    !! Sets the module of each USE statement, the parent of each extended
    !! type and the derived type of each variable, component and dummy
    !! argument. A name is looked up as Fortran does: the unit's own types,
    !! then those its USE statements make accessible (with ONLY lists,
    !! renames and re-exports), and for a submodule those of its host.
    !! Names that cannot be resolved, such as intrinsic modules or modules
    !! not in the model, are left at 0. The links are recomputed from
    !! scratch, so the call may be repeated after adding files.
    !!
    !! @param[inout] m
    !!   The model.
    !!
    !! @ingroup group_model_builder
    subroutine resolve_model(m)
        type(model), intent(inout) :: m
        !private
        integer :: i, md, proc, t

        do i = 1, m%n_uses
            m%uses(i)%module_ref = 0
            if (.not. m%uses(i)%intrinsic) m%uses(i)%module_ref = m%find_module(m%uses(i)%name, UNIT_MODULE)
        end do
        do i = 1, m%n_types
            m%types(i)%parent = 0
            if (m%types(i)%parent_name == '') cycle
            t = lookup_type(m, m%types(i)%module, 0, m%types(i)%parent_name)
            if (t /= i) m%types(i)%parent = t
        end do
        do i = 1, m%n_vars
            m%vars(i)%ts%type_ref = 0
            if (m%vars(i)%ts%base /= TS_TYPE .and. m%vars(i)%ts%base /= TS_CLASS) cycle
            if (m%vars(i)%ts%name == '*' .or. m%vars(i)%ts%name == '') cycle
            proc = 0
            select case (m%vars(i)%owner_kind)
            case (OWNER_MODULE)
                md = m%vars(i)%owner
            case (OWNER_TYPE)
                md = m%types(m%vars(i)%owner)%module
            case default
                proc = m%vars(i)%owner
                md = m%procs(proc)%module
            end select
            m%vars(i)%ts%type_ref = lookup_type(m, md, proc, m%vars(i)%ts%name)
        end do
    end subroutine

    !> @cond
    !> The type a name denotes inside procedure proc (0 for none) of unit md.
    integer function lookup_type(m, md, proc, name) result(t)
        type(model), intent(in)   :: m
        integer, intent(in)       :: md, proc
        character(*), intent(in)  :: name

        t = 0
        if (proc > 0) then
            t = via_uses(m, m%procs(proc)%first_use, m%procs(proc)%n_use, name, 0)
            if (t /= 0) return
        end if
        t = scope_type(m, md, name, 0)
    end function

    !> The type a name denotes in the specification part of unit md: its own
    !> types, those made accessible by its USE statements, and for a
    !> submodule, those of its host (parent submodule or ancestor module).
    recursive integer function scope_type(m, md, name, depth) result(t)
        type(model), intent(in)   :: m
        integer, intent(in)       :: md, depth
        character(*), intent(in)  :: name
        !private
        integer :: host, colon

        t = 0
        if (md <= 0 .or. depth > MAX_DEPTH) return
        t = m%local_type(md, name)
        if (t /= 0) return
        t = via_uses(m, m%modules(md)%first_use, m%modules(md)%n_use, name, depth)
        if (t /= 0) return
        if (m%modules(md)%kind == UNIT_SUBMODULE) then
            colon = index(m%modules(md)%parent, ':')
            if (colon > 0) then
                host = m%find_module(m%modules(md)%parent(colon + 1:), UNIT_SUBMODULE)
            else
                host = m%find_module(m%modules(md)%parent, UNIT_MODULE)
            end if
            if (host /= md) t = scope_type(m, host, name, depth + 1)
        end if
    end function

    !> The type a name denotes through the USE statements uses(first : first+n-1).
    recursive integer function via_uses(m, first, n, name, depth) result(t)
        type(model), intent(in)   :: m
        integer, intent(in)       :: first, n, depth
        character(*), intent(in)  :: name
        !private
        integer :: i, j, tgt
        logical :: hidden

        t = 0
        if (depth > MAX_DEPTH) return
        do i = first, first + n - 1
            tgt = m%uses(i)%module_ref
            if (tgt == 0) cycle
            hidden = .false.
            do j = m%uses(i)%first_rename, m%uses(i)%first_rename + m%uses(i)%n_rename - 1
                if (m%renames(j)%local == name) then
                    t = exported_type(m, tgt, m%renames(j)%original, depth + 1)
                    if (t /= 0) return
                    hidden = .true.
                else if (m%renames(j)%original == name .and. .not. m%uses(i)%only) then
                    ! Renamed: not accessible under its own name.
                    hidden = .true.
                end if
            end do
            if (.not. m%uses(i)%only .and. .not. hidden) then
                t = exported_type(m, tgt, name, depth + 1)
                if (t /= 0) return
            end if
        end do
    end function

    !> The type named name that module md makes accessible to its users:
    !> one of its public types, or a type it re-exports from a module it uses.
    recursive integer function exported_type(m, md, name, depth) result(t)
        type(model), intent(in)   :: m
        integer, intent(in)       :: md, depth
        character(*), intent(in)  :: name
        !private
        integer :: a

        t = 0
        if (md <= 0 .or. depth > MAX_DEPTH) return
        t = m%local_type(md, name)
        if (t /= 0) then
            if (m%types(t)%access /= ACCESS_PUBLIC) t = 0
            return
        end if
        a = listed_access(m, md, name)
        if (a == ACCESS_DEFAULT) a = m%modules(md)%default_access
        if (a /= ACCESS_PUBLIC) return
        t = via_uses(m, m%modules(md)%first_use, m%modules(md)%n_use, name, depth + 1)
    end function
    !> @endcond

end module

! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_model_dump Model dump
!! Lists the semantic model as readable text.
!!
!! The listing shows one line per entity, nested by indentation: units,
!! then their USE statements, variables, types with their components and
!! bindings, procedures with their dummy arguments, generics and
!! enumerations. Declarations are written as Fortran text.
!!
!! Features:
!! - `-> module::type` after a derived type shows where it was resolved,
!!   and `-> ?` a type that is not in the model;
!! - the accessibility of each entity is shown in brackets;
!! - the output is deterministic: it serves as a golden file in the tests.
!!
!! @par Limitations
!! The listing is meant for people and tests, not for reading back.
!!
!! @section model_dump_examples Examples
!!
!! 1. Print the model:
!! @code{.f90}
!!    character(:), allocatable :: text
!!
!!    text = ''
!!    call dump_model(m, text)
!!    write (*, '(a)', advance='no') text
!!    ...
!! @endcode
!!
!! For a module with an extended type, the listing reads:
!! @code{.unparsed}
!! module shapes
!!   use iso_fortran_env, intrinsic, only: real64
!!   type circle_t extends(shape_t) -> shapes::shape_t  [public]
!!     component real(dp) :: radius = 1.0  [public]
!!     binding area => circle_area pass(self)  [public]
!! ...
!! @endcode
module metafor_model_dump
    use metafor_model
    use metafor_text_buffer, only: text_buffer
    implicit none
    private
    public :: dump_model

    character(*), parameter :: NL = new_line('a')

contains

    !> Appends the listing of the model to a text.
    !!
    !! Every unit is listed, in the order it was added; each line ends with
    !! a newline.
    !!
    !! @param[in] m
    !!   The model.
    !! @param[inout] text
    !!   The text the listing is appended to; it must be allocated.
    !!
    !! @ingroup group_model_dump
    subroutine dump_model(m, text)
        type(model), intent(in)                  :: m
        character(:), allocatable, intent(inout) :: text
        !private
        type(text_buffer) :: b
        integer :: md

        do md = 1, m%n_modules
            call dump_unit(m, md, b)
        end do
        call b%append_to(text)
    end subroutine

    subroutine dump_unit(m, md, b)
        type(model), intent(in)            :: m
        integer, intent(in)                :: md
        type(text_buffer), intent(inout)   :: b
        !private
        integer :: i

        associate(u => m%modules(md))
            select case (u%kind)
            case (UNIT_MODULE)
                call b%put('module ' // u%name)
                if (u%default_access == ACCESS_PRIVATE) call b%put('  [default private]')
            case (UNIT_SUBMODULE)
                call b%put('submodule (' // u%parent // ') ' // u%name)
            case default
                call b%put('program ' // u%name)
            end select
            call b%put(NL)
            do i = u%first_use, u%first_use + u%n_use - 1
                call b%put('  ' // use_line(m, i) // NL)
            end do
            do i = u%first_type, u%first_type + u%n_type - 1
                call dump_type(m, i, b)
            end do
            do i = u%first_var, u%first_var + u%n_var - 1
                call b%put('  variable ' // var_line(m, i) // NL)
            end do
            do i = u%first_enum, u%first_enum + u%n_enum - 1
                call dump_enum(m, i, b)
            end do
            do i = u%first_generic, u%first_generic + u%n_generic - 1
                associate(g => m%generics(i))
                    call b%put('  generic ' // g%name // ' => ' // names(m, g%first_target, g%n_target) // &
                            access_tag(g%access) // NL)
                end associate
            end do
            do i = u%first_proc, u%first_proc + u%n_proc - 1
                call dump_proc(m, i, b)
            end do
        end associate
    end subroutine

    subroutine dump_type(m, t, b)
        type(model), intent(in)            :: m
        integer, intent(in)                :: t
        type(text_buffer), intent(inout)   :: b
        !private
        integer :: i

        associate(ty => m%types(t))
            call b%put('  type ' // ty%name)
            if (ty%n_param > 0) then
                call b%put('(')
                do i = ty%first_param, ty%first_param + ty%n_param - 1
                    if (i > ty%first_param) call b%put(', ')
                    call b%put(m%vars(i)%name)
                end do
                call b%put(')')
            end if
            if (iand(ty%attrs, TYPEATTR_ABSTRACT) /= 0) call b%put(' abstract')
            if (iand(ty%attrs, TYPEATTR_BIND_C) /= 0) call b%put(' bind(c)')
            if (iand(ty%attrs, TYPEATTR_SEQUENCE) /= 0) call b%put(' sequence')
            if (ty%parent_name /= '') call b%put(' extends(' // ty%parent_name // ')' // type_ref(m, ty%parent))
            call b%put(access_tag(ty%access) // NL)
            do i = ty%first_param, ty%first_param + ty%n_param - 1
                call b%put('    param ' // var_line(m, i) // NL)
            end do
            do i = ty%first_comp, ty%first_comp + ty%n_comp - 1
                call b%put('    component ' // var_line(m, i) // NL)
            end do
            do i = ty%first_binding, ty%first_binding + ty%n_binding - 1
                call b%put('    ' // binding_line(m, i) // NL)
            end do
        end associate
    end subroutine

    subroutine dump_enum(m, e, b)
        type(model), intent(in)            :: m
        integer, intent(in)                :: e
        type(text_buffer), intent(inout)   :: b
        !private
        integer :: i

        associate(en => m%enums(e))
            if (en%bind_c) then
                ! In two pieces: doxygen's Fortran scanner reads the whole
                ! enum statement in one literal as code and loses its place.
                call b%put('  enum' // ', bind(c)')
            else
                call b%put('  enumeration type ' // en%name)
            end if
            call b%put(access_tag(en%access) // NL)
            do i = en%first_value, en%first_value + en%n_value - 1
                call b%put('    enumerator ' // m%vars(i)%name)
                if (m%vars(i)%init /= '') call b%put(' = ' // m%vars(i)%init)
                call b%put(access_tag(m%vars(i)%access) // NL)
            end do
        end associate
    end subroutine

    subroutine dump_proc(m, p, b)
        type(model), intent(in)            :: m
        integer, intent(in)                :: p
        type(text_buffer), intent(inout)   :: b
        !private
        integer :: i

        associate(pr => m%procs(p))
            call b%put('  procedure ' // pr%name)
            select case (pr%kind)
            case (PROCKIND_FUNCTION); call b%put(' function')
            case (PROCKIND_SUBROUTINE); call b%put(' subroutine')
            case default; call b%put(' module-procedure')
            end select
            call prefix(PREFIX_PURE, 'pure')
            call prefix(PREFIX_ELEMENTAL, 'elemental')
            call prefix(PREFIX_IMPURE, 'impure')
            call prefix(PREFIX_RECURSIVE, 'recursive')
            call prefix(PREFIX_NON_RECURSIVE, 'non_recursive')
            call prefix(PREFIX_MODULE, 'module')
            call prefix(PREFIX_SIMPLE, 'simple')
            if (pr%abstract) then
                call b%put(' (abstract interface)')
            else if (pr%interface) then
                call b%put(' (interface')
                if (pr%generic /= '') call b%put(' ' // pr%generic)
                call b%put(')')
            end if
            if (pr%bind_c) then
                if (pr%bind_name /= '') then
                    call b%put(' bind(c, name=' // pr%bind_name // ')')
                else
                    call b%put(' bind(c)')
                end if
            end if
            call b%put(access_tag(pr%access) // NL)
            do i = pr%first_use, pr%first_use + pr%n_use - 1
                call b%put('    ' // use_line(m, i) // NL)
            end do
            do i = pr%first_arg, pr%first_arg + pr%n_arg - 1
                call b%put('    dummy ' // var_line(m, i, show_access=.false.) // NL)
            end do
            if (pr%result /= 0) call b%put('    result ' // var_line(m, pr%result, show_access=.false.) // NL)
        end associate
    contains
        subroutine prefix(bit, word)
            integer, intent(in)      :: bit
            character(*), intent(in) :: word

            if (iand(m%procs(p)%prefix, bit) /= 0) call b%put(' ' // word)
        end subroutine
    end subroutine

    function use_line(m, i) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: i
        character(:), allocatable :: s
        !private
        integer :: j

        associate(us => m%uses(i))
            s = 'use ' // us%name
            if (us%intrinsic) s = s // ', intrinsic'
            if (us%only) then
                s = s // ', only:'
            else if (us%n_rename > 0) then
                s = s // ','
            end if
            do j = us%first_rename, us%first_rename + us%n_rename - 1
                if (j > us%first_rename) s = s // ','
                s = s // ' ' // m%renames(j)%local
                if (m%renames(j)%original /= m%renames(j)%local) s = s // ' => ' // m%renames(j)%original
            end do
            if (.not. us%intrinsic .and. us%module_ref == 0 .and. .not. is_intrinsic_module(us%name)) &
                    s = s // '  [not in model]'
        end associate
    end function

    function var_line(m, v, show_access) result(s)
        type(model), intent(in)       :: m
        integer, intent(in)           :: v
        logical, intent(in), optional :: show_access
        character(:), allocatable     :: s
        !private
        logical :: tag

        tag = .true.
        if (present(show_access)) tag = show_access
        associate(x => m%vars(v))
            s = decl_text(x)
            if ((x%ts%base == TS_TYPE .or. x%ts%base == TS_CLASS) .and. x%ts%name /= '*') &
                    s = s // type_ref(m, x%ts%type_ref)
            if (tag) s = s // access_tag(x%access)
        end associate
    end function

    function binding_line(m, b) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: b
        character(:), allocatable :: s

        associate(bi => m%bindings(b))
            select case (bi%kind)
            case (BINDING_GENERIC)
                s = 'generic ' // bi%name // ' => ' // names(m, bi%first_target, bi%n_target)
            case (BINDING_FINAL)
                s = 'final :: ' // names(m, bi%first_target, bi%n_target)
            case default
                s = 'binding ' // bi%name
                if (iand(bi%attrs, BATTR_DEFERRED) /= 0) then
                    s = s // ' deferred interface(' // bi%interface // ')'
                else if (bi%procedure /= bi%name) then
                    s = s // ' => ' // bi%procedure
                end if
                if (bi%pass /= '') s = s // ' pass(' // bi%pass // ')'
                if (iand(bi%attrs, BATTR_NOPASS) /= 0) s = s // ' nopass'
                if (iand(bi%attrs, BATTR_NON_OVERRIDABLE) /= 0) s = s // ' non_overridable'
            end select
            if (bi%kind /= BINDING_FINAL) s = s // access_tag(bi%access)
        end associate
    end function

    !> @cond
    !> names(first : first+n-1) separated by commas.
    function names(m, first, n) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: first, n
        character(:), allocatable :: s
        !private
        integer :: i

        s = ''
        do i = first, first + n - 1
            if (i > first) s = s // ', '
            s = s // m%names(i)%s
        end do
    end function

    function type_ref(m, t) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: t
        character(:), allocatable :: s

        if (t > 0) then
            s = ' -> ' // m%qualified_name(t)
        else
            s = ' -> ?'
        end if
    end function

    function access_tag(a) result(s)
        integer, intent(in)       :: a
        character(:), allocatable :: s

        select case (a)
        case (ACCESS_PUBLIC); s = '  [public]'
        case (ACCESS_PRIVATE); s = '  [private]'
        case default; s = ''
        end select
    end function
    !> @endcond

end module

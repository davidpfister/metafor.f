! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_model_diagram Class diagrams
!! Draws the derived types of a semantic model as a class diagram, in the
!! DOT language of Graphviz or in Mermaid.
!!
!! Each derived type is a class: its components are the attributes, its
!! type-bound procedures the operations. Edges show the relations the model
!! resolved:
!! - `extends(parent)`: a generalization, an open arrow to the parent;
!! - a component of a derived type in the model: a composition (a filled
!!   diamond on the owner) or, for a POINTER component, an aggregation (an
!!   open diamond), labelled with the component's name.
!!
!! Features:
!! - `+` marks a public entity and `-` a private one;
!! - abstract types carry `<<abstract>>` and deferred bindings `*` (Mermaid)
!!   or `= 0` (DOT);
!! - the type parameters of a parameterized type follow its name;
!! - in DOT, the types of a module are grouped in a cluster;
!! - a parent outside the model is drawn as a plain class, with its name
!!   only.
!!
!! @par Limitations
!! Mermaid takes a member with parentheses for an operation: the
!! parentheses of a type (`real(dp)`) are written `~dp~`, which Mermaid
!! shows as `real<dp>`, and those of a shape as brackets (`x[:]`). A class
!! is named after its type, or after its module and type when two modules
!! have a type of that name. Enumerations, module variables and procedures
!! are not drawn.
!!
!! @section model_diagram_examples Examples
!!
!! 1. Write a diagram that Graphviz turns into a picture
!!    (`dot -Tsvg shapes.dot -o shapes.svg`):
!! @code{.f90}
!!    character(:), allocatable :: text
!!
!!    text = ''
!!    call dot_diagram(m, text)
!!    open (newunit=u, file='shapes.dot', status='replace')
!!    write (u, '(a)', advance='no') text
!!    close (u)
!!    ...
!! @endcode
!!
!! 2. The Mermaid diagram of a module with an extended type reads:
!! @code{.unparsed}
!! classDiagram
!!     class shape_t {
!!         <<abstract>>
!!         +name : character~len=:~
!!         +area()*
!!     }
!!     class circle_t {
!!         +radius : real~dp~
!!         +area()
!!     }
!!     shape_t <|-- circle_t
!!     ...
!! @endcode
module metafor_model_diagram
    use metafor_model
    use metafor_text_buffer, only: text_buffer
    implicit none
    private
    public :: dot_diagram, mermaid_diagram

    character(*), parameter :: NL = new_line('a')

contains

    !> Appends the class diagram of the model, in the DOT language, to a
    !! text.
    !!
    !! The text is a whole `digraph`: Graphviz's `dot` lays it out.
    !!
    !! @param[in] m
    !!   The model, resolved (see @ref metafor_model_builder::resolve_model
    !!   "resolve_model").
    !! @param[inout] text
    !!   The text the diagram is appended to; it must be allocated.
    !!
    !! @ingroup group_model_diagram
    subroutine dot_diagram(m, text)
        type(model), intent(in)                  :: m
        character(:), allocatable, intent(inout) :: text
        !private
        type(text_buffer) :: b
        integer :: md, t, i

        call b%put('digraph classes {' // NL)
        call b%put('    rankdir=BT;' // NL)
        call b%put('    node [shape=record, fontname="Helvetica", fontsize=10];' // NL)
        call b%put('    edge [fontname="Helvetica", fontsize=9];' // NL)
        do md = 1, m%n_modules
            associate(u => m%modules(md))
                if (u%n_type == 0) cycle
                call b%put('    subgraph "cluster_' // u%name // '" {' // NL)
                call b%put('        label="' // u%name // '";' // NL)
                do t = u%first_type, u%first_type + u%n_type - 1
                    call b%put('        ' // dot_class(m, t) // NL)
                end do
                call b%put('    }' // NL)
            end associate
        end do
        do t = 1, m%n_types
            associate(ty => m%types(t))
                if (ty%parent > 0) then
                    call b%put('    "' // class_id(m, t) // '" -> "' // class_id(m, ty%parent) // &
                            '" [arrowhead=empty];' // NL)
                else if (ty%parent_name /= '') then
                    call b%put('    "' // ty%parent_name // '" [label="' // record_escape(ty%parent_name) // '"];' // NL)
                    call b%put('    "' // class_id(m, t) // '" -> "' // ty%parent_name // '" [arrowhead=empty];' // NL)
                end if
                do i = ty%first_comp, ty%first_comp + ty%n_comp - 1
                    if (part_of(m, i) == 0) cycle
                    call b%put('    "' // class_id(m, t) // '" -> "' // class_id(m, part_of(m, i)) // &
                            '" [dir=back, arrowtail=' // trim(merge('odiamond', 'diamond ', &
                            iand(m%vars(i)%attrs, ATTR_POINTER) /= 0)) // ', label="' // m%vars(i)%name // '"];' // NL)
                end do
            end associate
        end do
        call b%put('}' // NL)
        call b%append_to(text)
    end subroutine

    !> Appends the class diagram of the model, in Mermaid, to a text.
    !!
    !! The text is a whole `classDiagram`, for a Markdown code block
    !! marked `mermaid`.
    !!
    !! @param[in] m
    !!   The model, resolved (see @ref metafor_model_builder::resolve_model
    !!   "resolve_model").
    !! @param[inout] text
    !!   The text the diagram is appended to; it must be allocated.
    !!
    !! @ingroup group_model_diagram
    subroutine mermaid_diagram(m, text)
        type(model), intent(in)                  :: m
        character(:), allocatable, intent(inout) :: text
        !private
        type(text_buffer) :: b
        integer :: t, i

        call b%put('classDiagram' // NL)
        do t = 1, m%n_types
            call mermaid_class(m, t, b)
        end do
        do t = 1, m%n_types
            associate(ty => m%types(t))
                if (ty%parent > 0) then
                    call b%put('    ' // class_id(m, ty%parent) // ' <|-- ' // class_id(m, t) // NL)
                else if (ty%parent_name /= '') then
                    call b%put('    ' // ty%parent_name // ' <|-- ' // class_id(m, t) // NL)
                end if
                do i = ty%first_comp, ty%first_comp + ty%n_comp - 1
                    if (part_of(m, i) == 0) cycle
                    call b%put('    ' // class_id(m, t) // trim(merge(' o-- ', ' *-- ', &
                            iand(m%vars(i)%attrs, ATTR_POINTER) /= 0)) // ' ' // class_id(m, part_of(m, i)) // &
                            ' : ' // m%vars(i)%name // NL)
                end do
            end associate
        end do
        call b%append_to(text)
    end subroutine

    ! ---- DOT

    ! One node statement: a record of the name, the components and the
    ! bindings.
    function dot_class(m, t) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: t
        character(:), allocatable :: s
        !private
        integer :: i

        associate(ty => m%types(t))
            s = ''
            if (iand(ty%attrs, TYPEATTR_ABSTRACT) /= 0) s = record_escape('<<abstract>>') // '\n'
            s = '{' // s // record_escape(ty%name // params(m, t, '(', ')')) // '|'
            do i = ty%first_comp, ty%first_comp + ty%n_comp - 1
                s = s // record_escape(visibility(m%vars(i)%access) // component_text(m%vars(i))) // '\l'
            end do
            s = s // '|'
            do i = ty%first_binding, ty%first_binding + ty%n_binding - 1
                s = s // record_escape(binding_text(m, i, .false.)) // '\l'
            end do
            s = '"' // class_id(m, t) // '" [label="' // s // '}"];'
        end associate
    end function

    ! Escapes the characters a record label gives a meaning to.
    function record_escape(x) result(s)
        character(*), intent(in)  :: x
        character(:), allocatable :: s
        !private
        integer :: i

        s = ''
        do i = 1, len(x)
            if (index('{}|<>"\', x(i:i)) > 0) s = s // '\'
            s = s // x(i:i)
        end do
    end function

    ! ---- Mermaid

    subroutine mermaid_class(m, t, b)
        type(model), intent(in)          :: m
        integer, intent(in)              :: t
        type(text_buffer), intent(inout) :: b
        !private
        integer :: i

        associate(ty => m%types(t))
            call b%put('    class ' // class_id(m, t) // params(m, t, '~', '~'))
            if (ty%n_comp + ty%n_binding == 0 .and. iand(ty%attrs, TYPEATTR_ABSTRACT) == 0) then
                call b%put(NL)
                return
            end if
            call b%put(' {' // NL)
            if (iand(ty%attrs, TYPEATTR_ABSTRACT) /= 0) call b%put('        <<abstract>>' // NL)
            do i = ty%first_comp, ty%first_comp + ty%n_comp - 1
                call b%put('        ' // visibility(m%vars(i)%access) // mermaid_text(component_text(m%vars(i))) // NL)
            end do
            do i = ty%first_binding, ty%first_binding + ty%n_binding - 1
                call b%put('        ' // binding_text(m, i, .true.) // NL)
            end do
            call b%put('    }' // NL)
        end associate
    end subroutine

    ! A member without parentheses, which Mermaid reads as an operation: those
    ! of a type become ~ (a generic), those of a shape brackets.
    function mermaid_text(x) result(s)
        character(*), intent(in)  :: x
        character(:), allocatable :: s
        !private
        integer :: i, colon

        colon = index(x, ' : ')
        s = x
        do i = 1, len(s)
            if (s(i:i) == '(') s(i:i) = merge('[', '~', i < colon)
            if (s(i:i) == ')') s(i:i) = merge(']', '~', i < colon)
        end do
    end function

    ! ---- both

    ! A component as `name(shape) : type, attributes`.
    function component_text(v) result(s)
        type(data_entity), intent(in) :: v
        character(:), allocatable     :: s

        s = v%name
        if (v%rank /= 0) s = s // '(' // v%shape // ')'
        select case (v%ts%base)
        case (TS_TYPE); s = s // ' : ' // v%ts%name
        case (TS_NONE)
        case default; s = s // ' : ' // typespec_text(v%ts)
        end select
        if (iand(v%attrs, ATTR_ALLOCATABLE) /= 0) s = s // ', allocatable'
        if (iand(v%attrs, ATTR_POINTER) /= 0) s = s // ', pointer'
    end function

    ! A binding as an operation: `+name()`, deferred `+name()*` (Mermaid) or
    ! `+name() = 0` (DOT); a generic `+name() generic`, a final
    ! procedure `+final(names)`.
    function binding_text(m, i, mermaid) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: i
        logical, intent(in)       :: mermaid
        character(:), allocatable :: s
        !private
        integer :: k

        associate(bi => m%bindings(i))
            select case (bi%kind)
            case (BINDING_FINAL)
                s = '+final('
                do k = bi%first_target, bi%first_target + bi%n_target - 1
                    if (k > bi%first_target) s = s // ', '
                    s = s // m%names(k)%s
                end do
                s = s // ')'
            case default
                s = bi%name
                if (mermaid) s = mermaid_text(s)
                s = visibility(bi%access) // s // '()'
                if (iand(bi%attrs, BATTR_DEFERRED) /= 0) s = s // trim(merge('*   ', ' = 0', mermaid))
                if (bi%kind == BINDING_GENERIC) s = s // ' generic'
            end select
        end associate
    end function

    ! The type parameters, between open and close, or ''.
    function params(m, t, open, close) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: t
        character(*), intent(in)  :: open, close
        character(:), allocatable :: s
        !private
        integer :: i

        s = ''
        associate(ty => m%types(t))
            if (ty%n_param == 0) return
            do i = ty%first_param, ty%first_param + ty%n_param - 1
                if (i > ty%first_param) s = s // ', '
                s = s // m%vars(i)%name
            end do
            s = open // s // close
        end associate
    end function

    ! The derived type in the model a component holds, or 0.
    integer function part_of(m, i) result(t)
        type(model), intent(in) :: m
        integer, intent(in)     :: i

        t = 0
        associate(v => m%vars(i))
            if (v%ts%base == TS_TYPE .or. v%ts%base == TS_CLASS) t = max(v%ts%type_ref, 0)
        end associate
    end function

    ! The name of a class: the type's, or module_type when another module
    ! has a type of that name.
    function class_id(m, t) result(s)
        type(model), intent(in)   :: m
        integer, intent(in)       :: t
        character(:), allocatable :: s
        !private
        integer :: k

        s = m%types(t)%name
        do k = 1, m%n_types
            if (k /= t .and. lower(m%types(k)%name) == lower(s)) then
                s = m%modules(m%types(t)%module)%name // '_' // s
                return
            end if
        end do
    end function

    function visibility(access) result(s)
        integer, intent(in)       :: access
        character(:), allocatable :: s

        select case (access)
        case (ACCESS_PUBLIC); s = '+'
        case (ACCESS_PRIVATE); s = '-'
        case default; s = ''
        end select
    end function

    pure function lower(x) result(s)
        character(*), intent(in) :: x
        character(len(x))        :: s
        !private
        integer :: i

        s = x
        do i = 1, len(s)
            if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') s(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function

end module

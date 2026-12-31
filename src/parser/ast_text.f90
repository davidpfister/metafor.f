! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_ast_text AST text
!! Writes syntax-tree expressions back as Fortran source text.
!!
!! The semantic model keeps kind and length parameters, array bounds,
!! initializers and binding names as text, the way they would be written in
!! a declaration. This module produces that text from the expression nodes
!! of @ref group_ast.
!!
!! Features:
!! - literals, names, function references, keyword arguments, component
!!   designators, substrings, complex constants, array constructors (with
!!   a type-spec) and implied-DO loops;
!! - operators with the parentheses their precedence and associativity need,
!!   plus those written in the source (`(a + b)` stays parenthesized);
!! - array bounds, including assumed shape (`:`), assumed size (`*`) and
!!   assumed rank (`..`).
!!
!! @par Design decisions
!! The text is normalized rather than copied from the source: one space
!! around binary operators, `", "` between list items, character literals
!! in double quotes. Two declarations that differ only in layout therefore
!! give the same text, which keeps the generated code and the golden files
!! stable.
!!
!! @par Limitations
!! Statements are not expressions: a node that is not an expression gives
!! `?`.
!!
!! @section ast_text_examples Examples
!!
!! 1. The text of an initializer, here `2 * (n + 1)` built by hand:
!! @code{.f90}
!!    integer :: two, n, one, sum, prod
!!
!!    two = new_node(N_INT, 1, 1);  nodes(two)%name = '2'
!!    n = new_node(N_NAME, 1, 1);   nodes(n)%name = 'n'
!!    one = new_node(N_INT, 1, 1);  nodes(one)%name = '1'
!!    sum = new_node(N_BINARY, 1, 1)
!!    nodes(sum)%op = OP_ADD; nodes(sum)%a = n; nodes(sum)%b = one
!!    prod = new_node(N_BINARY, 1, 1)
!!    nodes(prod)%op = OP_MUL; nodes(prod)%a = two; nodes(prod)%b = sum
!!    print '(a)', expr_text(prod)          ! 2 * (n + 1)
!!    ...
!! @endcode
!!
!! 2. The bounds and rank of a DIMENSION, from the shape node of an entity:
!! @code{.f90}
!!    ! real :: x(0:n, :)
!!    print '(a)', shape_text(nodes(entity)%b)    ! 0:n, :
!!    print '(i0)', shape_rank(nodes(entity)%b)   ! 2
!!    ...
!! @endcode
module metafor_ast_text
    use metafor_ast
    implicit none
    private
    public :: expr_text, shape_text, shape_rank, list_text

contains

    !> Returns the source text of an expression.
    !!
    !! Operands get parentheses when they bind less tightly than their
    !! operator; parentheses written in the source are kept.
    !!
    !! @param[in] id
    !!   The node of the expression, or 0.
    !! @return The text, such as `real64` or `size(a, 1) - 1`; `''` for 0
    !!   and `?` for a node that is not an expression.
    !!
    !! @ingroup group_ast_text
    recursive function expr_text(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s

        s = ''
        if (id <= 0) return
        associate(n => nodes(id))
            select case (n%kind)
            case (N_INT, N_REAL)
                s = n%name
            case (N_LOGIC)
                s = merge('.true. ', '.false.', n%ival == 1)
                s = trim(s)
                if (n%a /= 0) s = s // '_' // nodes(n%a)%name
            case (N_STR)
                s = quoted(n%name)
                if (n%a /= 0) s = nodes(n%a)%name // '_' // s
            case (N_NAME)
                s = n%name
            case (N_CPLX)
                s = '(' // expr_text(n%a) // ', ' // expr_text(n%b) // ')'
            case (N_UNARY)
                s = unary_text(id)
            case (N_BINARY)
                s = binary_text(id)
            case (N_CALL)
                s = n%name
                ! The type parameters of a structure constructor, t(k)(values).
                if (n%d /= 0) s = s // '(' // list_text(n%d) // ')'
                s = s // '(' // list_text(id) // ')'
            case (N_COINDEX)
                s = expr_text(n%a) // '[' // list_text(id) // ']'
            case (N_KWARG)
                if (n%b /= 0) then
                    ! A repeated value of DATA or an old-style initialization, r*c.
                    s = expr_text(n%a) // '*' // expr_text(n%b)
                else
                    s = n%name // '=' // expr_text(n%a)
                end if
            case (N_RANGE)
                s = range_text(id)
            case (N_COMPONENT)
                s = expr_text(n%a) // '%' // n%name
                if (n%nk > 0) s = s // '(' // list_text(id) // ')'
            case (N_SUBSTR)
                s = expr_text(n%a) // '(' // expr_text(n%b) // ')'
            case (N_COND)
                s = '(' // cond_text(id) // ')'
            case (N_MULTI)
                s = '@' // expr_text(n%a)
            case (N_ARRAY_CONS)
                s = '['
                if (n%op == BASE_DERIVED) then
                    s = s // n%name // ' :: '
                else if (n%op /= 0) then
                    s = s // base_word(n%op)
                    if (n%a /= 0) s = s // '(' // expr_text(n%a) // ')'
                    if (n%b /= 0) s = s // '(len=' // expr_text(n%b) // ')'
                    s = s // ' :: '
                end if
                s = s // list_text(id) // ']'
            case (N_IMPLIED_DO)
                s = '(' // list_text(id) // ', ' // expr_text(n%a) // ' = ' // expr_text(n%b) // ', ' // expr_text(n%c)
                if (n%d /= 0) s = s // ', ' // expr_text(n%d)
                s = s // ')'
            case (N_ARGLIST, N_SHAPE)
                s = list_text(id)
            case default
                ! Not an expression.
                s = '?'
            end select
        end associate
    end function

    !> Returns the children of a node as a comma-separated list.
    !!
    !! @param[in] id
    !!   A node whose children are expressions, such as an `N_ARGLIST`, or 0.
    !! @return The text of each child, separated by `", "`; `''` for 0 or a
    !!   node without children.
    !!
    !! @ingroup group_ast_text
    recursive function list_text(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s
        !private
        integer :: i

        s = ''
        if (id <= 0) return
        do i = 1, nodes(id)%nk
            if (i > 1) s = s // ', '
            s = s // expr_text(nodes(id)%kids(i))
        end do
    end function

    !> Returns the bounds of an array shape as text.
    !!
    !! @param[in] id
    !!   An `N_SHAPE` node, or 0.
    !! @return The bounds as written between the parentheses of a
    !!   DIMENSION, such as `0:n, :` or `..`; `''` for 0.
    !!
    !! @ingroup group_ast_text
    function shape_text(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s

        s = list_text(id)
    end function

    !> Returns the rank of an array shape.
    !!
    !! @param[in] id
    !!   An `N_SHAPE` node, or 0.
    !! @return The number of bounds; 0 for 0 (a scalar) and -1 for an
    !!   assumed rank (`..`).
    !!
    !! @ingroup group_ast_text
    integer function shape_rank(id) result(r)
        integer, intent(in) :: id
        !private
        integer :: i, k

        r = 0
        if (id <= 0) return
        do i = 1, nodes(id)%nk
            k = nodes(id)%kids(i)
            if (nodes(k)%kind == N_RANGE .and. nodes(k)%ival == 2) then
                r = -1
                return
            end if
        end do
        r = nodes(id)%nk
    end function

    !> @cond
    ! c1 ? e1 : c2 ? e2 : e, the kids of an N_COND; .nil. for an absent argument.
    recursive function cond_text(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s
        !private
        integer :: i

        s = ''
        do i = 1, nodes(id)%nk
            if (i > 1) s = s // merge(' ? ', ' : ', mod(i, 2) == 0)
            if (nodes(nodes(id)%kids(i))%kind == N_NAME .and. nodes(nodes(id)%kids(i))%name == '$nil') then
                s = s // '.nil.'
            else
                s = s // expr_text(nodes(id)%kids(i))
            end if
        end do
    end function

    recursive function range_text(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s

        associate(n => nodes(id))
            if (n%ival == 2) then
                s = '..'
                return
            end if
            s = expr_text(n%a) // ':'
            if (n%ival == 1) then
                s = s // '*'
            else
                s = s // expr_text(n%b)
            end if
            if (n%c /= 0) s = s // ':' // expr_text(n%c)
            ! A lone "*" (assumed size, or a PDT length): no colon.
            if (n%a == 0 .and. n%ival == 1 .and. n%c == 0) s = '*'
        end associate
    end function

    recursive function unary_text(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s
        !private
        character(:), allocatable :: x

        associate(n => nodes(id))
            if (n%op == OP_PLUS .and. n%ival == 1) then
                s = '(' // expr_text(n%a) // ')'
                return
            end if
            x = operand(n%a, prec(id), .false.)
            select case (n%op)
            case (OP_NOT); s = '.not. ' // x
            case (OP_NEG); s = '-' // x
            case (OP_PLUS); s = '+' // x
            case (OP_DEFINED); s = n%name // ' ' // x
            case default; s = x
            end select
        end associate
    end function

    recursive function binary_text(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s
        !private
        integer :: p
        logical :: right_assoc

        associate(n => nodes(id))
            p = prec(id)
            right_assoc = n%op == OP_POW
            s = operand(n%a, p, right_assoc) // ' ' // op_symbol(id) // ' ' // operand(n%b, p, .not. right_assoc)
        end associate
    end function

    !> The text of an operand of an operator of precedence p, parenthesized
    !> when it binds less tightly (or equally, on the side where the operator
    !> does not associate).
    recursive function operand(id, p, strict) result(s)
        integer, intent(in)       :: id, p
        logical, intent(in)       :: strict
        character(:), allocatable :: s
        !private
        integer :: q

        s = expr_text(id)
        q = prec(id)
        if (q < p .or. (strict .and. q == p)) s = '(' // s // ')'
    end function

    !> Precedence of the operator at id (higher binds tighter; 99 for a
    !> primary).
    integer function prec(id) result(p)
        integer, intent(in) :: id

        p = 99
        if (id <= 0) return
        associate(n => nodes(id))
            if (n%kind == N_UNARY) then
                if (n%op == OP_PLUS .and. n%ival == 1) return
                select case (n%op)
                case (OP_DEFINED); p = 11
                case (OP_NOT); p = 5
                case default; p = 8
                end select
            else if (n%kind == N_BINARY) then
                select case (n%op)
                case (OP_DEFINED); p = 1
                case (OP_EQV, OP_NEQV); p = 2
                case (OP_OR); p = 3
                case (OP_AND); p = 4
                case (OP_EQ, OP_NE, OP_LT, OP_LE, OP_GT, OP_GE); p = 6
                case (OP_CONCAT); p = 7
                case (OP_ADD, OP_SUB); p = 8
                case (OP_MUL, OP_DIV); p = 9
                case (OP_POW); p = 10
                end select
            end if
        end associate
    end function

    function op_symbol(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s

        select case (nodes(id)%op)
        case (OP_ADD); s = '+'
        case (OP_SUB); s = '-'
        case (OP_MUL); s = '*'
        case (OP_DIV); s = '/'
        case (OP_POW); s = '**'
        case (OP_EQ); s = '=='
        case (OP_NE); s = '/='
        case (OP_LT); s = '<'
        case (OP_LE); s = '<='
        case (OP_GT); s = '>'
        case (OP_GE); s = '>='
        case (OP_AND); s = '.and.'
        case (OP_OR); s = '.or.'
        case (OP_EQV); s = '.eqv.'
        case (OP_NEQV); s = '.neqv.'
        case (OP_CONCAT); s = '//'
        case (OP_DEFINED); s = nodes(id)%name
        case default; s = '?'
        end select
    end function

    function base_word(b) result(s)
        integer, intent(in)       :: b
        character(:), allocatable :: s

        select case (b)
        case (BASE_INTEGER); s = 'integer'
        case (BASE_REAL); s = 'real'
        case (BASE_LOGICAL); s = 'logical'
        case (BASE_DOUBLE); s = 'double precision'
        case (BASE_CHARACTER); s = 'character'
        case (BASE_COMPLEX); s = 'complex'
        case (BASE_DCOMPLEX); s = 'double complex'
        case default; s = ''
        end select
    end function

    !> A character literal: the value in double quotes, quotes doubled.
    function quoted(v) result(s)
        character(*), intent(in)  :: v
        character(:), allocatable :: s
        !private
        integer :: i

        s = '"'
        do i = 1, len(v)
            if (v(i:i) == '"') then
                s = s // '""'
            else
                s = s // v(i:i)
            end if
        end do
        s = s // '"'
    end function
    !> @endcond

end module

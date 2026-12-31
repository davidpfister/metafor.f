! Fortran 2023 features (not yet accepted by every compiler).
module f2023
    implicit none

    enumeration type :: color_t
        enumerator :: red, green
        enumerator blue
    end enumeration type color_t

    enumeration type, public :: level_t
        enumerator :: low, high
    end enumeration type

    ! the RANK clause, with a literal or a named constant
    integer, parameter :: two = 2
    real, rank(2), allocatable :: grid
    real, rank(two), allocatable :: plane
    ! a conditional expression and a BOZ constant in initializations
    integer, parameter :: mode = (two > 1 ? 10 : 20)
    integer :: mask = int(z'ff')
    ! TYPEOF and CLASSOF: the type of an earlier declaration
    typeof(grid), allocatable :: copy(:)

    type :: holder_t
        real, rank(1), allocatable :: values
    end type

contains

    simple function add(a, b) result(c)
        integer, intent(in) :: a, b
        integer :: c
        c = a + b
    end function add

end module f2023

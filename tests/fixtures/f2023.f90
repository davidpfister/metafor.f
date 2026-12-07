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

contains

    simple function add(a, b) result(c)
        integer, intent(in) :: a, b
        integer :: c
        c = a + b
    end function add

end module f2023

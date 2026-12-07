! Assorted Fortran 2008/2018 specification features.
module f2018
    use, intrinsic :: iso_fortran_env, only: int8, real64, character_kinds
    implicit none
    private
    public :: describe, int_kinds

    integer, parameter :: int_kinds(*) = [1, 2, 4, 8]
    integer, parameter :: mask = int(z'ff'), bits = int(b'1010'), octal = int(o'17')
    integer, parameter :: ascii = selected_char_kind('ascii')
    character(kind=ascii, len=*), parameter :: greeting = ascii_"hello"
    real(real64), parameter :: tiny_value = 1.0e-300_real64
    complex, parameter :: unit_i = (0.0, 1.0)
    logical, parameter :: flags(2) = [logical :: .true., .false.]
    type :: pair_t
        integer :: first = 0, second = 0
    end type pair_t
    type(pair_t), parameter :: pairs(2) = [pair_t :: pair_t(1, 2), pair_t(3, 4)]

contains

    subroutine describe(x)
        class(*), intent(in) :: x(..)
        select rank (x)
        rank (0)
            print *, 'scalar'
        rank default
            print *, 'rank', rank(x)
        end select
    end subroutine describe

    impure elemental function twice(x) result(y)
        integer, intent(in) :: x
        integer :: y
        y = 2*x
    end function twice

    recursive function fact(n) result(r)
        integer(int8), intent(in) :: n
        integer(int8) :: r
        if (n <= 1) then
            r = 1
        else
            r = n*fact(n - 1_int8)
        end if
    end function fact

    function make_pair(a, b) result(p)
        integer, intent(in) :: a, b
        type(pair_t) :: p
        p = pair_t(a, b)
    end function make_pair

    subroutine generic_sum(x, total)
        type(*), intent(in) :: x(*)
        integer, intent(out) :: total
        total = 0
    end subroutine generic_sum

    integer(kind=8) function wide(n)
        integer, intent(in) :: n
        wide = n
    end function wide

    character(len=10) function padded(s)
        character(len=*), intent(in) :: s
        padded = s
    end function padded

end module f2018

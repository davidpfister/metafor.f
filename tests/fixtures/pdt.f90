! Parameterized derived types (Fortran 2003).
module pdt
    use, intrinsic :: iso_fortran_env, only: real32, real64
    implicit none

    type :: matrix_t(k, rows, cols)
        integer, kind :: k = real64
        integer, len :: rows = 1, cols = 1
        real(kind=k) :: values(rows, cols)
        character(len=rows) :: tag
    end type matrix_t

    type, extends(matrix_t) :: labelled_t
        character(len=:), allocatable :: label
    end type labelled_t

    type(matrix_t(real32, 3, 3)) :: identity3
    type(matrix_t(k=real64, rows=:, cols=:)), allocatable :: dynamic

contains

    subroutine show(m)
        type(matrix_t(real64, *, *)), intent(in) :: m
        print *, m%rows, m%cols
    end subroutine show

end module pdt

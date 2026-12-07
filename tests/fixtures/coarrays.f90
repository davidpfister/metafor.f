! Coarray declarations (Fortran 2008/2018).
module coarrays
    implicit none

    real :: halo(100)[*]
    integer, codimension[*] :: counter
    real, allocatable :: grid(:, :)[:, :]
    integer :: total[2, *]
    real, dimension(10), codimension[3, *] :: block_data

    type :: field_t
        real, allocatable :: values(:)[:]
    end type field_t

    type(field_t) :: field_data

contains

    subroutine exchange(buf)
        real, intent(inout) :: buf(:)[*]
        sync all
        buf(1)[1] = buf(1)
    end subroutine exchange

end module coarrays

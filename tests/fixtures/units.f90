! Program units in any order: an external procedure, a main program, then a
! module after it, with an INCLUDE line between units.
include 'units_shared.inc'

subroutine external_sub(x)
    implicit none
    real, intent(inout) :: x
    x = x + 1
end subroutine external_sub

program main
    use late_module, only: late_t
    implicit none
    type(late_t) :: t
    call external_sub(t%v)
    print *, t%v
end program main

module late_module
    implicit none
    type :: late_t
        real :: v = 0
    end type late_t
end module late_module

real function external_fn(x)
    real, intent(in) :: x
    external_fn = 2*x
end function external_fn

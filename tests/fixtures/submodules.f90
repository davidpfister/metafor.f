! Separate module procedures and submodules (Fortran 2008).
module geometry
    implicit none
    private
    public :: point_t, distance, translate, origin

    type :: point_t
        real :: x = 0, y = 0
    end type point_t

    interface
        module function distance(a, b) result(d)
            type(point_t), intent(in) :: a, b
            real :: d
        end function distance

        module subroutine translate(p, dx, dy)
            type(point_t), intent(inout) :: p
            real, intent(in) :: dx, dy
        end subroutine translate

        pure module function origin() result(o)
            type(point_t) :: o
        end function origin
    end interface

end module geometry

submodule (geometry) geometry_impl
    implicit none

    real, parameter :: eps = 1.0e-6

contains

    module function distance(a, b) result(d)
        type(point_t), intent(in) :: a, b
        real :: d
        d = sqrt((a%x - b%x)**2 + (a%y - b%y)**2)
    end function distance

    module procedure translate
        p%x = p%x + dx
        p%y = p%y + dy
    end procedure translate

end submodule geometry_impl

submodule (geometry:geometry_impl) geometry_origin
contains
    module procedure origin
        o = point_t(0, 0)
    end procedure
end submodule

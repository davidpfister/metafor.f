! Cross-file model test, 1/3: base types; module default PRIVATE.
module geo_base
    implicit none
    private
    public :: point_t, shape_t, origin, area

    integer, parameter :: dp = kind(1.0d0)

    type :: point_t
        real(dp) :: x = 0, y = 0
    end type point_t

    type, abstract :: shape_t
        type(point_t) :: center
        character(len=:), allocatable :: name
    contains
        procedure(area_iface), deferred :: area_of
        procedure :: describe
        generic :: area => area_of
    end type shape_t

    ! Not public: not reachable from other modules.
    type :: hidden_t
        integer :: secret = 42
    end type hidden_t

    type(point_t), parameter :: origin = point_t(0, 0)

    abstract interface
        pure function area_iface(self) result(a)
            import :: shape_t, dp
            class(shape_t), intent(in) :: self
            real(dp) :: a
        end function area_iface
    end interface

    interface area
        module procedure point_area
    end interface area

contains

    subroutine describe(self)
        class(shape_t), intent(in) :: self
        print *, self%center%x, self%center%y
    end subroutine describe

    pure function point_area(p) result(a)
        type(point_t), intent(in) :: p
        real(dp) :: a
        a = 0*p%x
    end function point_area

end module geo_base

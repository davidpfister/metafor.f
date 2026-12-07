! Generator fixture: how kinds are named in generated code, and which
! bindings are callable by name.
module gen_kinds
    use, intrinsic :: iso_fortran_env, only: int32, real32
    implicit none
    private
    public :: rk, holder_t, pdt_t, alias_t

    integer, parameter :: rk = real32
    integer, parameter :: hidden = int32

    type :: holder_t
        real(rk) :: x = 0
        integer(hidden) :: n = 0
        type(holder_t), pointer :: next => null()
        class(*), allocatable :: anything
    contains
        procedure :: set_x
        procedure :: set_n
        procedure, nopass :: make
        procedure :: plus
        generic :: operator(+) => plus
        procedure :: bump
        procedure :: resize
        procedure, private :: secret
    end type holder_t

    type :: pdt_t(k)
        integer, kind :: k = 4
        real(k) :: v
    end type pdt_t

    type :: alias_t
        integer :: i = 0
    end type alias_t

contains

    !> A kind public in this module: imported from it.
    subroutine set_x(self, v)
        class(holder_t), intent(inout) :: self
        real(rk), intent(in) :: v
        self%x = v
    end subroutine set_x

    !> A private kind: the generated code cannot name it.
    subroutine set_n(self, v)
        class(holder_t), intent(inout) :: self
        integer(hidden), intent(in) :: v
        self%n = v
    end subroutine set_n

    !> NOPASS, a kind from an intrinsic module, a derived type result.
    function make(v) result(h)
        integer(int32), intent(in) :: v
        type(holder_t) :: h
        h%x = real(v, rk)
    end function make

    function plus(a, b) result(c)
        class(holder_t), intent(in) :: a, b
        type(holder_t) :: c
        c%x = a%x + b%x
    end function plus

    !> A derived type dummy of the reflected type itself.
    subroutine bump(self, other)
        class(holder_t), intent(inout) :: self
        type(holder_t), intent(in) :: other
        self%x = self%x + other%x
    end subroutine bump

    !> An ALLOCATABLE dummy it may change: not callable.
    subroutine resize(self, v)
        class(holder_t), intent(in) :: self
        real(rk), allocatable, intent(inout) :: v(:)
        if (allocated(v)) v = v*self%x
    end subroutine resize

    subroutine secret(self)
        class(holder_t), intent(in) :: self
    end subroutine secret

end module gen_kinds

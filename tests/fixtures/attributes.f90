! Attribute statements and other specification statements.
module attributes
    implicit none (type, external)

    integer, parameter :: n = 8, dp = kind(1.0d0)
    real(dp), protected :: table(n)
    real, target :: buffer(n, n)
    real :: wide(n, n), split_na&   ! a name split across lines
        &me(n)
    real, pointer :: view(:, :) => null()
    real, volatile :: flag
    real, asynchronous :: inbox(16)
    character(len=*), parameter :: version = "1.0"
    character :: code*4, names(3)*8
    logical, save :: ready = .false.
    integer :: a, b, c, d
    real :: x(3), y(3), z(3), pi
    integer :: e1, e2

    dimension :: d(10)
    allocatable :: c(:)
    save :: a
    target :: b
    protected :: b
    volatile :: a
    asynchronous :: x
    parameter (pi = 3.14159)

    common /blk/ x, y
    namelist /settings/ a, b, ready
    data z /1.0, 2.0, 3.0/
    equivalence (e1, e2)

contains

    subroutine kernel(m, v, w, opt)
        integer, intent(in) :: m
        real, contiguous, intent(inout) :: v(:)
        real, value :: w
        real :: opt
        intent(in) :: w
        optional :: opt
        dimension :: opt(m)
        v = v*w
    end subroutine kernel

end module attributes

block data init_blk
    real :: x(3), y(3)
    common /blk/ x, y
    data y /3*0.0/
end block data init_blk

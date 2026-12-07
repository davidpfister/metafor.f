module test_module1
    use iso_fortran_env

    public :: simple_type

    type :: simple_type
        integer :: a
        real :: b
    end type

end module

module test_module2
    use test_module1, only: simple_type

    type :: visibility_type
        private
        integer :: x
    contains
        private
        procedure, pass(this), public :: sub => test_sub
    end type

contains

    subroutine test_sub(this, a)
        use, intrinsic :: iso_c_binding, only: DWORD => c_long, c_int
        class(simple_type), intent(in) :: this
        integer(DWORD), intent(in) :: a

        print*, a
    end subroutine

end module

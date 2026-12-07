! Copy of tests/fixtures/basic_types.f90, compiled here as user code (with
! IMPLICIT NONE and accessibility statements added; its default kinds are kept on purpose).
module test_basic_types
    use, intrinsic :: iso_fortran_env, only: &
            rp => real64
    implicit none
    private
    public :: simple_type, simple_type2, simple_type3, simple_type4, simple_type5, simple_type6, &
            simple_type7, simple_type8, visibility_type

    type :: simple_type
        integer :: a
        real :: b
    end type

    type :: simple_type2
        private
        double precision :: a
    end type

    type :: simple_type3
        double precision, private :: a
    end type

    type :: simple_type4
        real(rp), public :: a
    end type

    type :: simple_type5
        real(rp), allocatable :: a(:, :)
    end type

    type :: simple_type6
        real(rp), allocatable :: a(:)
    end type

    type :: simple_type7
        type(simple_type) :: sp(2, 5)
        character(:), allocatable :: a
    end type

    type :: simple_type8
        class(*), pointer :: b, c
        integer, pointer :: d
        character(:), allocatable :: a
    end type

    type :: visibility_type
        private
        integer :: x
    end type

end module

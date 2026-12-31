module test_basic_types
    use, intrinsic :: iso_fortran_env, only: rp => real64
    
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
        type(simple_type) :: sp(2,5)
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

    ! kinds of character and logical literals
    character(len=3) :: ascii = 1_'abc'
    logical(1) :: small = .true._1
    ! PROCEDURE(TYPE(intrinsic-type-spec))
    procedure(type(real)), pointer :: fn => null()

end module

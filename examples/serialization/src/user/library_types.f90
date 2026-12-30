!> The user's types: nothing in this module knows about serialization.
!> metafor reads it and writes the reflection code of src/generated.
module library_types
    use, intrinsic :: iso_fortran_env, only: dp => real64, i8 => int64
    implicit none
    private
    public :: person, book, library, dp, i8

    type :: person
        character(:), allocatable :: name
        integer :: born = 0
    end type

    type :: book
        character(:), allocatable :: title
        character(len=13) :: isbn = ''
        type(person) :: author
        integer :: year = 0
        real(dp) :: price = 0
        logical :: available = .true.
        real :: ratings(3) = 0
        integer, allocatable :: chapters(:)
        character(:), allocatable :: subjects(:)
    end type

    type :: library
        character(:), allocatable :: name
        integer(i8) :: visitors = 0
        type(book) :: books(2)
        type(person), allocatable :: director
        type(person), allocatable :: staff(:)
    end type

end module

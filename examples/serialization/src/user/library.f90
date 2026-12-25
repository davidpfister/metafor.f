!> The user's types: nothing in this module knows about serialization.
!> metafor reads it and writes the reflection code of src/generated.
module library
    use, intrinsic :: iso_fortran_env, only: dp => real64, i8 => int64
    implicit none
    private
    public :: person_t, book_t, library_t, dp, i8

    type :: person_t
        character(:), allocatable :: name
        integer :: born = 0
    end type

    type :: book_t
        character(:), allocatable :: title
        character(len=13) :: isbn = ''
        type(person_t) :: author
        integer :: year = 0
        real(dp) :: price = 0
        logical :: available = .true.
        real :: ratings(3) = 0
        integer, allocatable :: chapters(:)
        character(:), allocatable :: subjects(:)
    end type

    type :: library_t
        character(:), allocatable :: name
        integer(i8) :: visitors = 0
        type(book_t) :: books(2)
        type(person_t), allocatable :: director
        type(person_t), allocatable :: staff(:)
    end type

end module

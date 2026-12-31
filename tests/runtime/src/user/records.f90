!> Types for the serialization tests: a component of each kind the
!> serializers read and write, and two they skip (a pointer, a rank-2 array).
module records
    use, intrinsic :: iso_fortran_env, only: int8, int16, int64, real32, real64
    implicit none
    private
    public :: tag, record

    type :: tag
        character(:), allocatable :: label
        integer :: weight = 0
    end type

    type :: record
        integer(int8) :: tiny = 0
        integer(int16) :: small = 0
        integer :: plain = 0
        integer(int64) :: big = 0
        real(real32) :: single = 0
        real(real64) :: double = 0
        logical :: flag = .false.
        character(8) :: code = ''
        character(:), allocatable :: note
        integer :: fixed(3) = 0
        real(real64), allocatable :: values(:)
        logical, allocatable :: switches(:)
        character(:), allocatable :: words(:)
        type(tag) :: main
        type(tag), allocatable :: extra
        type(tag) :: pair(2)
        type(tag), allocatable :: tags(:)
        real(real64) :: grid(2, 2) = 0
        integer, pointer :: link => null()
    end type

end module

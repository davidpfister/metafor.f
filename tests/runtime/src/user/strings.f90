!> Character array components and arguments: gfortran loses the length of the
!> elements in several uses of CLASS(*) arrays of characters.
module strings
    implicit none
    private
    public :: strings_t

    type :: strings_t
        character(7), allocatable :: fixed(:)
        character(:), allocatable :: deferred(:)
        character(5) :: static(3) = ''
        character(4), pointer :: ptr(:) => null()
        character(:), pointer :: deferred_ptr(:) => null()
        character(4), allocatable :: table(:, :)
        character(:), allocatable :: grid(:, :)
        character(:), allocatable :: joined
    contains
        procedure :: join
        procedure :: twice
        procedure :: join_allocatable
        procedure :: pointed
        procedure :: pointed_deferred
        procedure :: first
    end type

contains

    !> joined: the elements of list, each between brackets.
    subroutine join(self, list)
        class(strings_t), intent(inout) :: self
        character(*), intent(in)        :: list(:)
        !private
        integer :: i

        self%joined = ''
        do i = 1, size(list)
            self%joined = self%joined // '[' // trim(list(i)) // ']'
        end do
    end subroutine

    !> list followed by itself.
    function twice(self, list) result(res)
        class(strings_t), intent(in) :: self
        character(*), intent(in)     :: list(:)
        character(6)                 :: res(2 * size(list))

        res(:size(list)) = list
        res(size(list) + 1:) = list
        if (allocated(self%joined)) res(1) = self%joined
    end function

    !> join for an allocatable list: invoke gives it a copy.
    subroutine join_allocatable(self, list)
        class(strings_t), intent(inout)       :: self
        character(:), allocatable, intent(in) :: list(:)

        call self%join(list)
    end subroutine

    !> The pointer component: evaluate gives a copy of its target.
    function pointed(self) result(res)
        class(strings_t), intent(in) :: self
        character(4), pointer        :: res(:)

        res => self%ptr
    end function

    function pointed_deferred(self) result(res)
        class(strings_t), intent(in) :: self
        character(:), pointer        :: res(:)

        ! gfortran 16 loses the length of the elements with
        ! res => self%deferred_ptr
        call point(self%deferred_ptr, res)
    end function

    subroutine point(list, res)
        character(:), pointer, intent(in)  :: list(:)
        character(:), pointer, intent(out) :: res(:)

        res => list
    end subroutine

    !> A scalar pointer: null when the pointer component is.
    function first(self) result(res)
        class(strings_t), intent(in) :: self
        character(4), pointer        :: res

        res => null()
        if (associated(self%ptr)) res => self%ptr(1)
    end function

end module

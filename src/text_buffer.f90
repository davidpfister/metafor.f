!> @file
!! @defgroup group_text_buffer Text buffer
!! A growable character buffer for building large texts.
!!
!! The printers of metafor (syntax trees, semantic models) and the code
!! generator build texts of hundreds of kilobytes piece by piece. Appending
!! with `text = text // piece` creates, at every step, a temporary as long as
!! the whole text, which some compilers place on the stack (ifx does) and
!! which copies the text each time: large outputs overflow the stack and the
!! cost grows quadratically. @ref metafor_text_buffer::text_buffer
!! "text_buffer" keeps the text on the heap and grows it geometrically, so
!! appending is amortized constant time.
!!
!! Features:
!! - Appending pieces of any length (@ref metafor_text_buffer::text_buffer::put "put").
!! - Copying the collected text to a deferred-length character variable
!!   (@ref metafor_text_buffer::text_buffer::append_to "append_to").
!!
!! @section text_buffer_examples Examples
!!
!! 1. Build a text, then get it:
!! @code{.f90}
!!    type(text_buffer) :: b
!!    character(:), allocatable :: text
!!    call b%put('module m' // new_line('a'))
!!    call b%put('end module m' // new_line('a'))
!!    text = ''
!!    call b%append_to(text)
!!    ...
!! @endcode
!!
!! 2. A printer that appends to the text of its caller:
!! @code{.f90}
!!    subroutine dump(items, text)
!!        character(:), allocatable, intent(inout) :: text
!!        type(text_buffer) :: b
!!        integer :: k
!!        do k = 1, size(items)
!!            call b%put(items(k)%name // new_line('a'))
!!        end do
!!        call b%append_to(text)      ! text keeps what it held before
!!    end subroutine
!!    ...
!! @endcode
module metafor_text_buffer
    implicit none
    private

    !> A character buffer that grows on the heap as text is appended.
    !!
    !! The buffer holds the text appended so far in the first `n` characters
    !! of `s`; the rest of `s` is spare capacity. Its capacity starts at 4096
    !! characters and at least doubles when a piece does not fit, so a text
    !! of length L costs O(L) copies in all. A default-initialized buffer is
    !! empty and ready to use; it needs no constructor.
    !!
    !! @section text_buffer_type_examples Examples
    !!
    !! @code{.f90}
    !!    type(text_buffer) :: b
    !!    character(:), allocatable :: listing
    !!    integer :: k
    !!    do k = 1, 100000
    !!        call b%put('line' // new_line('a'))
    !!    end do
    !!    listing = ''
    !!    call b%append_to(listing)
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_text_buffer
    type, public :: text_buffer
        character(:), allocatable :: s  !< Storage: the text in s(1:n), then spare capacity.
        integer :: n = 0                !< Length of the text appended so far.
    contains
        procedure :: put
        procedure :: append_to
    end type

contains

    !> Appends a piece of text to the buffer.
    !!
    !! The storage is allocated on first use and grows (at least doubling)
    !! when the piece does not fit, so repeated appends stay cheap.
    !!
    !! @param[inout] b
    !!   The buffer.
    !! @param[in] x
    !!   The text to append (may be empty).
    !!
    !! @ingroup group_text_buffer
    subroutine put(b, x)
        class(text_buffer), intent(inout)   :: b
        character(*), intent(in)            :: x
        !private
        character(:), allocatable :: tmp
        integer :: need

        need = b%n + len(x)
        if (.not. allocated(b%s)) allocate(character(max(4096, need)) :: b%s)
        if (need > len(b%s)) then
            allocate(character(max(2 * len(b%s), need)) :: tmp)
            tmp(1:b%n) = b%s(1:b%n)
            call move_alloc(tmp, b%s)
        end if
        b%s(b%n + 1:need) = x
        b%n = need
    end subroutine

    !> Appends the contents of the buffer to a character variable.
    !!
    !! The text already in `text` is kept and the buffer's contents follow
    !! it; the buffer itself is left unchanged, so it can be appended to
    !! several variables.
    !!
    !! @param[in] b
    !!   The buffer.
    !! @param[inout] text
    !!   The variable that receives the text; allocated as `''` first when
    !!   it is not allocated.
    !!
    !! @ingroup group_text_buffer
    subroutine append_to(b, text)
        class(text_buffer), intent(in)           :: b
        character(:), allocatable, intent(inout) :: text
        !private
        character(:), allocatable :: tmp
        integer :: old

        if (.not. allocated(text)) text = ''
        old = len(text)
        allocate(character(old + b%n) :: tmp)
        tmp(1:old) = text
        if (b%n > 0) tmp(old + 1:) = b%s(1:b%n)
        call move_alloc(tmp, text)
    end subroutine

end module

!> Shared helpers of the test programs (which use the macros of
!> include/assertion.inc): golden files and file contents.
module test_support
    use metafor_base, only: diags, &
            clear_diags, &
            failing
    use metafor_parser, only: parse_file
    use metafor_model, only: model_t
    use metafor_model_builder, only: build_file, &
            resolve_model
    implicit none
    private
    public :: matches_golden, load_model, write_file, read_file, first_difference, line_at

    character(*), parameter :: LF = achar(10)

contains

    !> Whether text matches the golden file at path; prints the first
    !> difference when it does not. With update, the golden file is
    !> rewritten instead (and the result is true).
    logical function matches_golden(text, path, update) result(ok)
        character(*), intent(in) :: text, path
        logical, intent(in)      :: update
        !private
        character(:), allocatable :: golden
        integer :: line_no

        ok = .true.
        if (update) then
            call write_file(path, text)
            print '(4x,a)', 'golden file written: ' // path
            return
        end if
        ok = read_file(path, golden)
        if (.not. ok) then
            print '(4x,a)', 'missing golden file ' // path // ' (run with --update)'
            return
        end if
        line_no = first_difference(text, golden)
        ok = line_no == 0
        if (.not. ok) then
            print '(4x,a)', path // ': first difference at line ' // itoa(line_no)
            print '(4x,a)', 'got:      ' // line_at(text, line_no)
            print '(4x,a)', 'expected: ' // line_at(golden, line_no)
        end if
    end function

    !> Parse files into a fresh model, then resolve it. False when a file
    !> fails to parse (its first diagnostic is printed).
    logical function load_model(m, files) result(ok)
        type(model_t), intent(inout) :: m
        character(*), intent(in)     :: files(:)
        !private
        integer :: k, root

        ok = .true.
        call m%clear()
        do k = 1, size(files)
            call clear_diags()
            root = parse_file(trim(files(k)))
            if (failing .or. root == 0) then
                print '(4x,a,":",i0,": ",a)', diags(1)%file, diags(1)%line, diags(1)%msg
                ok = .false.
                cycle
            end if
            call build_file(m, root, trim(files(k)))
        end do
        call resolve_model(m)
    end function

    pure function itoa(i) result(s)
        integer, intent(in)       :: i
        character(:), allocatable :: s
        !private
        character(16) :: buf

        write(buf, '(i0)') i
        s = trim(buf)
    end function

    ! ---------------------------------------------------------------- files
    subroutine write_file(path, text)
        character(*), intent(in) :: path, text
        !private
        integer :: u

        open(newunit=u, file=path, access='stream', form='unformatted', status='replace', action='write')
        write(u) text
        close(u)
    end subroutine

    logical function read_file(path, text) result(ok)
        character(*), intent(in)               :: path
        character(:), allocatable, intent(out) :: text
        !private
        character(:), allocatable :: raw
        integer :: u, ios, n, k, m

        ok = .false.
        open(newunit=u, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
        if (ios /= 0) return
        inquire(unit = u, size=n)
        allocate(character(n) :: raw)
        read(u, iostat=ios) raw
        close(u)
        if (ios /= 0) return
        ! Drop carriage returns (a checkout with CRLF line ends).
        allocate(character(n) :: text)
        m = 0
        do k = 1, n
            if (raw(k:k) == achar(13)) cycle
            m = m + 1
            text(m:m) = raw(k:k)
        end do
        text = text(1:m)
        ok = .true.
    end function

    ! The first line (from 1) where a and b differ, or 0.
    integer function first_difference(a, b) result(line)
        character(*), intent(in) :: a, b
        !private
        integer :: k

        line = 0
        if (a == b .and. len(a) == len(b)) return
        line = 1
        do k = 1, min(len(a), len(b))
            if (a(k:k) /= b(k:k)) return
            if (a(k:k) == LF) line = line + 1
        end do
    end function

    function line_at(text, n) result(s)
        character(*), intent(in)  :: text
        integer, intent(in)       :: n
        character(:), allocatable :: s
        !private
        integer :: k, line, start

        line = 1
        start = 1
        s = ''
        do k = 1, len(text)
            if (text(k:k) == LF) then
                if (line == n) then
                    s = text(start:k - 1)
                    return
                end if
                line = line + 1
                start = k + 1
            end if
        end do
        if (line == n) s = text(start:)
    end function

end module

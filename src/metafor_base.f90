! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_base Base
!! Kinds, diagnostics and process exit shared by the front end and the model.
!!
!! Every stage of metafor, the lexer, the parser, the syntax tree and the
!! semantic model, reports problems the same way and needs the same few
!! utilities. This module holds them:
!! - the kinds used throughout (@ref metafor_base::i4 "i4", `i8`, `sp`, `dp`);
!! - diagnostics: errors and warnings located by file, line and column;
!! - the name of the source being processed, and the mapping from lines of
!!   a program text made of several files back to each file;
!! - leaving the process with an exit status.
!!
!! @par Two error modes
!! By default an error ends the process: @ref metafor_base::die "die" prints
!! `file:line:col: error: message` on standard error and exits with the code
!! given (@ref metafor_base::exit_source_error "EXIT_SOURCE_ERROR" for errors
!! in the input). With @ref metafor_base::recover "recover" set, which the
!! command-line tools and the tests do, @ref metafor_base::die "die" records
!! the first error of the file in @ref metafor_base::diags "diags", sets
!! @ref metafor_base::failing "failing" and returns: the parser stops at the
!! end of the file and the caller reports, then goes on with the next file
!! after @ref metafor_base::clear_diags "clear_diags". Warnings are always
!! recorded and never stop anything.
!!
!! The diagnostics are module variables: the front end processes one file
!! at a time and is not thread-safe.
!!
!! @section base_examples Examples
!!
!! 1. Parse files in recover mode and report their diagnostics:
!! @code{.f90}
!!    recover = .true.
!!    do k = 1, size(files)
!!        call clear_diags()
!!        root = parse_file(files(k))
!!        do i = 1, n_diags
!!            print '(a,":",i0,":",i0,": ",a)', diags(i)%file, diags(i)%line, &
!!                diags(i)%col, diags(i)%msg
!!        end do
!!        if (failing) cycle               ! this file failed: go on with the next
!!        ...
!!    end do
!! @endcode
!!
!! 2. Report a problem from a stage of the front end:
!! @code{.f90}
!!    call warn(line, col, 'preprocessor line skipped')
!!    call die(line, col, 'expected ")"', EXIT_SOURCE_ERROR)
!!    if (failing) return                  ! recover mode: unwind to the caller
!! @endcode
!!
!! 3. Small utilities:
!! @code{.f90}
!!    print '(a)', lower('Circle_T')            ! circle_t
!!    print '(a)', object_of('x%center%y')      ! x
!!    print '(a)', int_str(42_i8)               ! 42
!! @endcode
module metafor_base
    use, intrinsic :: iso_fortran_env, only: int32, &
            int64, &
            real32, &
            real64, &
            output_unit, &
            error_unit
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    private
    public :: i4, i8, sp, dp, lower, int_str, object_of, die, quit, source_name, set_source_name, add_source_file, &
            EXIT_SOURCE_ERROR, EXIT_RUNTIME_ERROR, exit_hook, failing, hook_proc
    public :: diag_t, diags, n_diags, recover, warn, clear_diags, SEV_ERROR, SEV_WARNING

    !> Kind of 32-bit integers (`int32`).
    !! @ingroup group_base
    integer, parameter :: i4 = int32, i8 = int64, sp = real32, dp = real64
    !> @var i8
    !! Kind of 64-bit integers (`int64`).
    !! @ingroup group_base
    !> @var sp
    !! Kind of single precision reals (`real32`).
    !! @ingroup group_base
    !> @var dp
    !! Kind of double precision reals (`real64`).
    !! @ingroup group_base

    !> Exit status for an error in the input source.
    !! @ingroup group_base
    integer, parameter :: EXIT_SOURCE_ERROR = 1, EXIT_RUNTIME_ERROR = 2
    !> @var EXIT_RUNTIME_ERROR
    !! Exit status for a failure at run time.
    !! @ingroup group_base

    !> Severity of a diagnostic (@ref metafor_base::diag_t "diag_t"): an
    !! error; the file failed.
    !! @ingroup group_base
    integer, parameter :: SEV_ERROR = 1, SEV_WARNING = 2
    !> @var SEV_WARNING
    !! Severity of a diagnostic: a warning; processing goes on.
    !! @ingroup group_base

    !> A diagnostic: an error or a warning about a place in a source file.
    !!
    !! Diagnostics are recorded in @ref metafor_base::diags "diags" by
    !! @ref metafor_base::warn "warn" and, in recover mode, by
    !! @ref metafor_base::die "die". The location is already mapped to the
    !! file that holds the line (see @ref metafor_base::add_source_file
    !! "add_source_file"), so it can be printed as `file:line:col`.
    !!
    !! @section diag_t_examples Examples
    !! @code{.f90}
    !!    do i = 1, n_diags
    !!        if (diags(i)%severity == SEV_ERROR) &
    !!            print '(a,":",i0,": ",a)', diags(i)%file, diags(i)%line, diags(i)%msg
    !!    end do
    !! @endcode
    !!
    !! @ingroup group_base
    type :: diag_t
        integer :: severity = SEV_ERROR      !< @ref metafor_base::sev_error "SEV_ERROR" or @ref metafor_base::sev_warning "SEV_WARNING".
        character(:), allocatable :: file    !< The file the diagnostic is about (`<input>` for a text without name).
        integer :: line = 0, col = 0         !< Line and column in that file, from 1.
        character(:), allocatable :: msg     !< The message.
    end type
    !> The diagnostics recorded since the last @ref metafor_base::clear_diags
    !! "clear_diags", in `diags(1:n_diags)` (the array may be larger).
    !! @ingroup group_base
    type(diag_t), allocatable :: diags(:)
    !> The number of diagnostics recorded in @ref metafor_base::diags "diags".
    !! @ingroup group_base
    integer :: n_diags = 0
    !> Whether errors are recorded rather than fatal (see the module
    !! description). Off by default.
    !! @ingroup group_base
    logical :: recover = .false.

    !> The name of the source being processed, used in diagnostics when no
    !! file of @ref metafor_base::add_source_file "add_source_file" holds the
    !! line; set by @ref metafor_base::set_source_name "set_source_name".
    !! @ingroup group_base
    character(:), allocatable :: source_name

    !> @cond

    ! A program of several source files is compiled as one text: the name of
    ! each file and the line of that text where it starts.
    ! A run of lines of the program text from one file: its first line in the
    ! text is line local of the file. A file has several runs when it
    ! INCLUDEs others, or is resumed after them.
    type :: source_file_t
        character(:), allocatable :: name
        integer :: first = 1, local = 1
    end type
    type(source_file_t), allocatable :: source_files(:)

    !> @endcond

    !> Interface of @ref metafor_base::exit_hook "exit_hook": a procedure
    !! without arguments.
    !!
    !! It lets a program run code (save a state, close a log) when
    !! @ref metafor_base::quit "quit" ends the process normally, without the
    !! base module knowing about it.
    !!
    !! @ingroup group_base
    abstract interface
        subroutine hook_proc()
            implicit none
        end subroutine
    end interface
    !> A procedure called once when the process ends normally through
    !! @ref metafor_base::quit "quit"; not after an error. Null by default.
    !! @ingroup group_base
    procedure(hook_proc), pointer :: exit_hook => null()
    !> Whether an error has been reported for the current file (in recover
    !! mode: whether its processing failed). Reset by
    !! @ref metafor_base::clear_diags "clear_diags".
    !! @ingroup group_base
    logical :: failing = .false.

    !> @cond
    interface
        subroutine c_exit(status) bind(c, name='exit')
            import :: c_int
            implicit none
            integer(c_int), value :: status
        end subroutine
    end interface
    !> @endcond

contains

    !> Sets the name of the source being processed.
    !!
    !! Diagnostics about lines that no file registered with
    !! @ref metafor_base::add_source_file "add_source_file" holds name this
    !! source; the parser sets it to the file it reads.
    !!
    !! @param[in] name
    !!   The name, usually a file path.
    !!
    !! @ingroup group_base
    subroutine set_source_name(name)
        character(*), intent(in) :: name

        source_name = name
    end subroutine

    !> Registers a file of a program text made of several files.
    !!
    !! A program of several source files (or a file with INCLUDE lines) is
    !! processed as one text. Each call records that, from line `first` of
    !! that text on, lines come from file `name`, starting at its line
    !! `local`; diagnostics then report the file and its own line numbers. A
    !! file has several runs when it includes others, or is resumed after
    !! them.
    !!
    !! @param[in] name
    !!   The file.
    !! @param[in] first
    !!   The line of the program text where the run starts.
    !! @param[in] local
    !!   The line of the file that line `first` is (default 1).
    !!
    !! @ingroup group_base
    subroutine add_source_file(name, first, local)
        character(*), intent(in)      :: name
        integer, intent(in)           :: first
        integer, intent(in), optional :: local
        !private
        type(source_file_t), allocatable :: tmp(:)
        integer :: n

        if (.not. allocated(source_files)) allocate(source_files(0))
        n = size(source_files)
        allocate(tmp(n + 1))
        tmp(1:n) = source_files
        tmp(n + 1)%name = name
        tmp(n + 1)%first = first
        tmp(n + 1)%local = 1
        if (present(local)) tmp(n + 1)%local = local
        call move_alloc(tmp, source_files)
    end subroutine

    !> Returns the object of a component designator.
    !!
    !! @param[in] name
    !!   A name such as `x%a%b`.
    !! @return The part before the first `%` (`x`), or all of `name` when it
    !!   has none.
    !!
    !! @ingroup group_base
    pure function object_of(name) result(r)
        character(*), intent(in)  :: name
        character(:), allocatable :: r

        r = name(1:index(name // '%', '%') - 1)
    end function

    !> Converts a string to lower case.
    !!
    !! Only the ASCII letters `A` to `Z` change, which is what Fortran names
    !! need: they compare without regard to case.
    !!
    !! @param[in] s
    !!   The string.
    !! @return `s` in lower case, of the same length.
    !!
    !! @ingroup group_base
    pure function lower(s) result(r)
        character(*), intent(in) :: s
        character(len(s))        :: r
        !private
        integer :: i, c

        r = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) r(i:i) = achar(c + 32)
        end do
    end function

    !> Formats an integer without blanks.
    !!
    !! @param[in] i
    !!   The integer, of kind @ref metafor_base::i8 "i8".
    !! @return Its decimal text, as `i0` gives it.
    !!
    !! @ingroup group_base
    function int_str(i) result(s)
        integer(i8), intent(in)   :: i
        character(:), allocatable :: s
        !private
        character(24) :: buf

        write(buf, '(i0)') i
        s = trim(buf)
    end function

    !> Ends the process with an exit status.
    !!
    !! Standard output and standard error are flushed first, and
    !! @ref metafor_base::exit_hook "exit_hook" is called when it is set and
    !! no error was reported. The process ends through the C library's
    !! `exit`, so a nonzero status prints no STOP message.
    !!
    !! @param[in] code
    !!   The exit status (0 for success).
    !!
    !! @ingroup group_base
    subroutine quit(code)
        integer, intent(in) :: code
        !private
        procedure(hook_proc), pointer :: h

        if (associated(exit_hook) .and. .not. failing) then
            h => exit_hook
            exit_hook => null()
            call h()
        end if
        flush(output_unit)
        flush(error_unit)
        call c_exit(int(code, c_int))
    end subroutine

    !> @cond
    ! The file holding a line of the program text, and the line in that file.
    subroutine locate(line, where, at)
        integer, intent(in)                    :: line
        character(:), allocatable, intent(out) :: where
        integer, intent(out)                   :: at
        !private
        integer :: k

        if (allocated(source_name)) then
            where = source_name
        else
            where = '<input>'
        end if
        at = line
        if (allocated(source_files)) then
            do k = size(source_files), 1, -1
                if (line >= source_files(k)%first) then
                    where = source_files(k)%name
                    at = line - source_files(k)%first + source_files(k)%local
                    exit
                end if
            end do
        end if
    end subroutine

    subroutine record(severity, line, col, msg)
        integer, intent(in)      :: severity, line, col
        character(*), intent(in) :: msg
        !private
        type(diag_t), allocatable :: tmp(:)
        character(:), allocatable :: where
        integer :: at

        call locate(line, where, at)
        if (.not. allocated(diags)) allocate(diags(16))
        if (n_diags == size(diags)) then
            allocate(tmp(2 * n_diags))
            tmp(1:n_diags) = diags(1:n_diags)
            call move_alloc(tmp, diags)
        end if
        n_diags = n_diags + 1
        diags(n_diags)%severity = severity
        diags(n_diags)%file = where
        diags(n_diags)%line = at
        diags(n_diags)%col = col
        diags(n_diags)%msg = msg
    end subroutine

    !> @endcond

    !> Records a warning.
    !!
    !! The warning is added to @ref metafor_base::diags "diags" with its
    !! location mapped to the file that holds the line. A warning never stops
    !! processing and does not set @ref metafor_base::failing "failing".
    !!
    !! @param[in] line
    !!   The line of the program text.
    !! @param[in] col
    !!   The column.
    !! @param[in] msg
    !!   The message.
    !!
    !! @ingroup group_base
    subroutine warn(line, col, msg)
        integer, intent(in)      :: line, col
        character(*), intent(in) :: msg

        call record(SEV_WARNING, line, col, msg)
    end subroutine

    !> Forgets the diagnostics, before processing another file.
    !!
    !! @ref metafor_base::n_diags "n_diags" becomes 0 and
    !! @ref metafor_base::failing "failing" false.
    !!
    !! @ingroup group_base
    subroutine clear_diags()
        n_diags = 0
        failing = .false.
    end subroutine

    !> Reports an error.
    !!
    !! Without @ref metafor_base::recover "recover", prints
    !! `file:line:col: error: message` on standard error and ends the process
    !! with status `code` (see @ref metafor_base::quit "quit"). With
    !! @ref metafor_base::recover "recover", records the error in
    !! @ref metafor_base::diags "diags" (only the first error of a file; later
    !! ones are consequences), sets @ref metafor_base::failing "failing" and
    !! returns: the caller must then unwind.
    !!
    !! @param[in] line
    !!   The line of the program text.
    !! @param[in] col
    !!   The column.
    !! @param[in] msg
    !!   The message.
    !! @param[in] code
    !!   The exit status, such as @ref metafor_base::exit_source_error
    !!   "EXIT_SOURCE_ERROR".
    !!
    !! @ingroup group_base
    subroutine die(line, col, msg, code)
        integer, intent(in)      :: line, col, code
        character(*), intent(in) :: msg
        !private
        character(:), allocatable :: where
        integer :: at

        if (recover) then
            if (.not. failing) call record(SEV_ERROR, line, col, msg)
            failing = .true.
            return
        end if
        call locate(line, where, at)
        failing = .true.
        flush(output_unit)
        write(error_unit, '(a)') where // ':' // int_str(int(at, i8)) // ':' // &
                int_str(int(col, i8)) // ': error: ' // msg
        call quit(code)
    end subroutine

end module

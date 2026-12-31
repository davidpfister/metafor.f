! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_sources Sources
!! Turns the inputs of the command line into a list of Fortran source files.
!!
!! The command-line tools accept three kinds of input, and this module
!! expands each one into source files:
!! - a file, taken as it is, whatever its extension;
!! - a folder, searched recursively for free-form sources;
!! - an `fpm.toml`, standing for the source folders of the package it
!!   describes.
!!
!! Features:
!! - recognises the free-form extensions `.f90`, `.f95`, `.f03`, `.f08`,
!!   `.f18` and `.f23`, in either case;
!! - skips hidden folders (`.git`, ...) and `build/`, where fpm keeps its
!!   output and the sources of dependencies;
!! - reads the `source-dir` keys of an fpm manifest and adds fpm's default
!!   folders (`src`, `app`, `test`, `example`) when they exist;
!! - keeps each path once, in the order it was first found.
!!
!! @par Design decisions
!! The order of the files is fixed, sorted by name within each folder, so
!! that the generated code does not depend on the order in which the file
!! system lists entries. The manifest is read line by line with a small
!! subset of TOML (tables, `key = value`, comments), which is all that the
!! `source-dir` keys need; it does not depend on a TOML library. Folders are
!! walked with @ref group_fs.
!!
!! @par Limitations
!! Fixed form (`.f`, `.for`) is not supported. Sources such as `.F90` are
!! collected but read as they are, without preprocessing. Multi-line TOML
!! values and inline tables in the manifest are not understood.
!!
!! @section sources_examples Examples
!!
!! 1. Collect the sources of a folder:
!! @code{.f90}
!!    type(path_list) :: files
!!    integer :: stat, k
!!    character(:), allocatable :: msg
!!
!!    call collect_sources('src', files, stat, msg)
!!    if (stat /= 0) error stop msg
!!    do k = 1, files%n
!!        print '(a)', files%get(k)
!!    end do
!!    ...
!! @endcode
!!
!! 2. Collect from several inputs; a file found twice is listed once:
!! @code{.f90}
!!    do k = 1, size(inputs)
!!        call collect_sources(inputs(k)%chars, files, stat, msg)
!!        if (stat /= 0) print '(a,": ",a)', inputs(k)%chars, msg
!!    end do
!!    ...
!! @endcode
!!
!! 3. List the source folders of an fpm package:
!! @code{.f90}
!!    type(path_list) :: dirs
!!
!!    call fpm_source_dirs('fpm.toml', dirs, stat, msg)
!!    ! dirs: ./src, ./app, ./test, ... (those that exist)
!!    ...
!! @endcode
module metafor_sources
    use metafor_fs, only: list_directory, &
            is_directory, &
            join_path, &
            parent_directory, &
            dir_entry, &
            ENTRY_FILE, &
            ENTRY_DIR
    implicit none
    private
    public :: collect_sources, is_fortran_source, fpm_source_dirs

    !> @cond
    type :: path_entry
        character(:), allocatable :: s
    end type
    !> @endcond

    !> A list of paths without duplicates, in the order they were added.
    !!
    !! The list starts empty and grows as needed. Adding a path that is
    !! already there does nothing, so collecting from overlapping inputs
    !! yields each file once. Paths are compared as written: `src/a.f90` and
    !! `./src/a.f90` are different entries.
    !!
    !! @section path_list_examples Examples
    !! @code{.f90}
    !!    type(path_list) :: list
    !!
    !!    call list%add('src/a.f90')
    !!    call list%add('src/b.f90')
    !!    call list%add('src/a.f90')        ! already there: ignored
    !!    print '(i0)', list%n              ! 2
    !!    print '(a)', list%get(2)          ! src/b.f90
    !!    print '(l1)', list%has('src/b.f90')  ! T
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_sources
    type, public :: path_list
        type(path_entry), allocatable :: items(:) !< The storage; only the first `n` are in use.
        integer :: n = 0 !< The number of paths in the list.
    contains
        procedure :: add => list_add
        procedure :: has => list_has
        procedure :: get => list_get
    end type

contains

    !> Adds the sources named by one input to a list.
    !!
    !! An input whose last component is `fpm.toml` stands for the source
    !! folders of its package (see @ref metafor_sources::fpm_source_dirs
    !! "fpm_source_dirs"), each searched as a folder. A folder is searched
    !! recursively for free-form sources, sorted by name within each folder,
    !! skipping hidden folders and `build/`. Any other existing path is added
    !! as it is, whatever its extension. Paths already in the list are not
    !! added again.
    !!
    !! @param[in] input
    !!   A file, a folder or the path of an `fpm.toml`.
    !! @param[inout] files
    !!   The list the sources are added to.
    !! @param[out] stat
    !!   0 on success; nonzero when `input` does not exist or the manifest
    !!   cannot be read.
    !! @param[out] msg
    !!   The reason for a nonzero `stat`, or `''`.
    !!
    !! @ingroup group_sources
    subroutine collect_sources(input, files, stat, msg)
        character(*), intent(in)               :: input
        type(path_list), intent(inout)         :: files
        integer, intent(out)                   :: stat
        character(:), allocatable, intent(out) :: msg
        !private
        type(path_list) :: dirs
        integer :: k
        logical :: exists

        stat = 0
        msg = ''
        if (base_name(input) == 'fpm.toml') then
            call fpm_source_dirs(input, dirs, stat, msg)
            if (stat /= 0) return
            do k = 1, dirs%n
                call walk(dirs%get(k), files)
            end do
        else if (is_directory(input)) then
            call walk(input, files)
        else
            inquire(file=input, exist=exists)
            if (.not. exists) then
                stat = 1
                msg = 'no such file or folder'
                return
            end if
            call files%add(input)
        end if
    end subroutine

    !> Tests whether a file name has a free-form Fortran source extension.
    !!
    !! The extensions are `f90`, `f95`, `f03`, `f08`, `f18` and `f23`, in
    !! any case. Only the text after the last dot counts.
    !!
    !! @param[in] name
    !!   A file name or path.
    !! @return `.true.` for a free-form source, such as `shapes.f90` or
    !!   `io.F08`; `.false.` for `legacy.f`, `notes.txt` or `Makefile`.
    !!
    !! @ingroup group_sources
    pure logical function is_fortran_source(name) result(yes)
        character(*), intent(in) :: name
        !private
        integer :: dot

        yes = .false.
        dot = index(name, '.', back=.true.)
        if (dot == 0) return
        select case (lower(name(dot + 1:)))
        case ('f90', 'f95', 'f03', 'f08', 'f18', 'f23')
            yes = .true.
        end select
    end function

    !> Adds the existing source folders of an fpm package to a list.
    !!
    !! The folders are the `source-dir` of `[library]` and of each
    !! `[[executable]]`, `[[test]]` and `[[example]]` table, in the order of
    !! the manifest, then fpm's defaults `src`, `app`, `test` and `example`.
    !! Each is taken relative to the folder of the manifest, and only the
    !! folders that exist are added.
    !!
    !! @param[in] path
    !!   The path of the `fpm.toml`.
    !! @param[inout] dirs
    !!   The list the folders are added to.
    !! @param[out] stat
    !!   0 on success; nonzero when the manifest cannot be read.
    !! @param[out] msg
    !!   The reason for a nonzero `stat`, or `''`.
    !!
    !! @ingroup group_sources
    subroutine fpm_source_dirs(path, dirs, stat, msg)
        character(*), intent(in)               :: path
        type(path_list), intent(inout)         :: dirs
        integer, intent(out)                   :: stat
        character(:), allocatable, intent(out) :: msg
        !private
        character(*), parameter :: defaults(*) = [character(7) :: 'src', 'app', 'test', 'example']
        type(path_list) :: declared
        character(:), allocatable :: root, line, table, key, value
        character(4096) :: buf
        integer :: u, ios, eq, k

        stat = 0
        msg = ''
        root = parent_directory(path)
        open(newunit=u, file=path, status='old', action='read', iostat=ios)
        if (ios /= 0) then
            stat = 1
            msg = 'cannot read the manifest'
            return
        end if
        table = ''
        do
            read(u, '(a)', iostat=ios) buf
            if (ios /= 0) exit
            line = trim(adjustl(strip_comment(buf)))
            if (len(line) == 0) cycle
            if (line(1:1) == '[') then
                table = lower(trim(adjustl(line(1:index(line // ']', ']') - 1))))
                table = trim(adjustl(table(verify(table, '[') :)))
                cycle
            end if
            eq = index(line, '=')
            if (eq == 0) cycle
            key = lower(trim(line(1:eq - 1)))
            value = unquote(trim(adjustl(line(eq + 1:))))
            if (key == 'source-dir' .and. any(table == [character(10) :: 'library', 'executable', 'test', &
                    'example'])) call declared%add(value)
        end do
        close(u)
        do k = 1, declared%n
            call add_dir(declared%get(k))
        end do
        do k = 1, size(defaults)
            call add_dir(trim(defaults(k)))
        end do
    contains
        subroutine add_dir(rel)
            character(*), intent(in) :: rel
            !private
            character(:), allocatable :: d

            d = join_path(root, rel)
            if (is_directory(d)) call dirs%add(d)
        end subroutine
    end subroutine

    !> @cond
    !> Add the sources under folder dir, sorted by name within each folder.
    recursive subroutine walk(dir, files)
        character(*), intent(in)         :: dir
        type(path_list), intent(inout)   :: files
        !private
        type(dir_entry), allocatable :: entries(:)
        integer :: stat, k

        call list_directory(dir, entries, stat)
        if (stat /= 0) return
        call sort_entries(entries)
        do k = 1, size(entries)
            associate(e => entries(k))
                if (e%kind == ENTRY_DIR) then
                    if (e%name(1:1) == '.' .or. e%name == 'build') cycle
                    call walk(join_path(dir, e%name), files)
                else if (e%kind == ENTRY_FILE .and. is_fortran_source(e%name)) then
                    call files%add(join_path(dir, e%name))
                end if
            end associate
        end do
    end subroutine

    !> Sort entries by name (insertion sort: folders are small).
    subroutine sort_entries(entries)
        type(dir_entry), intent(inout) :: entries(:)
        !private
        type(dir_entry) :: e
        integer :: i, j

        do i = 2, size(entries)
            e = entries(i)
            j = i - 1
            do while (j >= 1)
                if (.not. lgt(entries(j)%name, e%name)) exit
                entries(j + 1) = entries(j)
                j = j - 1
            end do
            entries(j + 1) = e
        end do
    end subroutine

    !> @endcond

    ! ------------------------------------------------------------------

    !> Appends a path unless the list already holds it.
    !!
    !! The storage starts at 64 entries and doubles when full.
    !!
    !! @param[inout] list
    !!   The list.
    !! @param[in] path
    !!   The path to add, compared as written.
    !!
    !! @ingroup group_sources
    subroutine list_add(list, path)
        class(path_list), intent(inout)   :: list
        character(*), intent(in)          :: path
        !private
        type(path_entry), allocatable :: tmp(:)
        integer :: k

        if (list%has(path)) return
        if (.not. allocated(list%items)) allocate(list%items(64))
        if (list%n == size(list%items)) then
            allocate(tmp(2 * size(list%items)))
            do k = 1, list%n
                call move_alloc(list%items(k)%s, tmp(k)%s)
            end do
            call move_alloc(tmp, list%items)
        end if
        list%n = list%n + 1
        list%items(list%n)%s = path
    end subroutine

    !> Tests whether the list holds a path.
    !!
    !! @param[in] list
    !!   The list.
    !! @param[in] path
    !!   The path, compared as written.
    !! @return `.true.` when `path` was added before.
    !!
    !! @ingroup group_sources
    logical function list_has(list, path) result(yes)
        class(path_list), intent(in)   :: list
        character(*), intent(in)       :: path
        !private
        integer :: k

        yes = .false.
        do k = 1, list%n
            if (list%items(k)%s == path) then
                yes = .true.
                return
            end if
        end do
    end function

    !> Returns the path at a position of the list.
    !!
    !! @param[in] list
    !!   The list.
    !! @param[in] k
    !!   The position, from 1 to `list%n`.
    !! @return The `k`-th path added.
    !!
    !! @ingroup group_sources
    function list_get(list, k) result(path)
        class(path_list), intent(in)   :: list
        integer, intent(in)            :: k
        character(:), allocatable      :: path

        path = list%items(k)%s
    end function

    !> @cond
    !> The last component of path.
    pure function base_name(path) result(name)
        character(*), intent(in)  :: path
        character(:), allocatable :: name

        name = path(scan(path, '/\', back=.true.) + 1:)
    end function

    !> A TOML line without its comment (a "#" outside quotes).
    pure function strip_comment(line) result(s)
        character(*), intent(in)  :: line
        character(:), allocatable :: s
        !private
        integer :: k
        character :: q

        q = ' '
        do k = 1, len(line)
            if (q /= ' ') then
                if (line(k:k) == q) q = ' '
            else if (line(k:k) == '"' .or. line(k:k) == "'") then
                q = line(k:k)
            else if (line(k:k) == '#') then
                s = line(1:k - 1)
                return
            end if
        end do
        s = line
    end function

    pure function unquote(v) result(s)
        character(*), intent(in)  :: v
        character(:), allocatable :: s
        !private
        integer :: n

        s = v
        n = len(s)
        if (n >= 2) then
            if ((s(1:1) == '"' .and. s(n:n) == '"') .or. (s(1:1) == "'" .and. s(n:n) == "'")) s = s(2:n - 1)
        end if
    end function

    pure function lower(s) result(t)
        character(*), intent(in) :: s
        character(len(s))        :: t
        !private
        integer :: i, c

        t = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) t(i:i) = achar(c + 32)
        end do
    end function
    !> @endcond

end module

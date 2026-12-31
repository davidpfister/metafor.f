! SPDX-License-Identifier: MIT
! From fformat (https://github.com/jacobwilliams/fformat, src/ffmt_fs.F90),
! Copyright (c) 2026 Jacob Williams, MIT License; changed only for this
! repository's tools: the name of the module (ffmt_fs there), the layout of
! `codee format`, for fortitude IMPLICIT NONE in interface bodies, allow
! comments and a local variable renamed in is_directory, and the
! documentation, rewritten for Doxygen.
!> @file
!! @defgroup group_fs File system
!! Portable file system access that standard Fortran lacks.
!!
!! Standard Fortran can open files but cannot list a directory or tell a
!! directory from a file. This module provides both, plus the path handling
!! that goes with them, so that metafor can collect the sources of a folder
!! tree (see @ref group_sources). It is written in Fortran only, with
!! interfaces to the functions of the operating system and no C code to
!! build:
!! - on Windows (where the compilers define `_WIN32`: gfortran with
!!   MinGW-w64, ifx, flang), the Windows API functions of kernel32, which
!!   every program links, so no POSIX layer such as MinGW is needed;
!! - elsewhere, `opendir`, `readdir` and `closedir`, which POSIX systems
!!   provide.
!!
!! Features:
!! - Listing the entries of a directory, each classified as a file, a
!!   directory or something else (@ref metafor_fs::list_directory
!!   "list_directory", @ref metafor_fs::dir_entry "dir_entry").
!! - Telling whether a path is a directory (@ref metafor_fs::is_directory
!!   "is_directory").
!! - The current directory, absolute paths, parent directories and joining
!!   paths (@ref metafor_fs::current_directory "current_directory",
!!   @ref metafor_fs::absolute_path "absolute_path",
!!   @ref metafor_fs::parent_directory "parent_directory",
!!   @ref metafor_fs::join_path "join_path").
!!
!! @par Links and walks
!! A link to a directory (a symbolic link, or a junction on Windows) is
!! reported as @ref metafor_fs::entry_other "ENTRY_OTHER", not as a
!! directory, so that a recursive walk built on @ref metafor_fs::list_directory
!! "list_directory" never follows a link back into a tree it is visiting.
!!
!! @par Portability
!! Only 64-bit Windows is supported: 32-bit Windows calls the API with the
!! `stdcall` convention, which `bind(c)` does not give. On POSIX systems the
!! layout of `struct dirent` differs between systems, and between versions
!! of one (macOS has two), so it is found at run time: the offset of `d_name`
!! is where the `.` and `..` entries, which every listing has, show their
!! names. The known layouts are Linux (offset 19), macOS (21), FreeBSD (24),
!! and MinGW or macOS with 32-bit inodes (8). Where the layout has a `d_type`
!! field it is used; otherwise a directory is recognized by opening it.
!!
!! The module comes from fformat (Jacob Williams, MIT License).
!!
!! @section fs_examples Examples
!!
!! 1. List a directory:
!! @code{.f90}
!!    type(dir_entry), allocatable :: entries(:)
!!    integer :: k, stat
!!    call list_directory('src', entries, stat)
!!    if (stat /= 0) error stop 'cannot read src'
!!    do k = 1, size(entries)
!!        if (entries(k)%kind == ENTRY_FILE) print '(a)', entries(k)%name
!!    end do
!!    ...
!! @endcode
!!
!! 2. Build paths:
!! @code{.f90}
!!    print '(a)', join_path('src', 'metafor.f90')        ! src/metafor.f90
!!    print '(a)', parent_directory('/a/b/c')             ! /a/b
!!    print '(a)', absolute_path('src')                   ! <current directory>/src
!!    ...
!! @endcode
!!
!! 3. Walk a tree recursively, without following links:
!! @code{.f90}
!!    recursive subroutine walk(dir)
!!        character(*), intent(in) :: dir
!!        type(dir_entry), allocatable :: entries(:)
!!        integer :: k, stat
!!        call list_directory(dir, entries, stat)
!!        if (stat /= 0) return
!!        do k = 1, size(entries)
!!            select case (entries(k)%kind)
!!            case (ENTRY_FILE)
!!                print '(a)', join_path(dir, entries(k)%name)
!!            case (ENTRY_DIR)
!!                call walk(join_path(dir, entries(k)%name))
!!            end select                      ! ENTRY_OTHER (links) is skipped
!!        end do
!!    end subroutine
!!    ...
!! @endcode
module metafor_fs
    use, intrinsic :: iso_c_binding
    implicit none
    private

    public :: list_directory, is_directory, join_path, current_directory, absolute_path, parent_directory

    !> Kind of a directory entry: a regular file, or a link to one.
    !! @ingroup group_fs
    integer, parameter, public :: ENTRY_FILE = 1
    !> Kind of a directory entry: a directory.
    !! @ingroup group_fs
    integer, parameter, public :: ENTRY_DIR = 2
    !> Kind of a directory entry: a link to a directory, or anything else
    !! (device, socket...). A walk does not descend into these.
    !! @ingroup group_fs
    integer, parameter, public :: ENTRY_OTHER = 3

    !> One entry of a directory listing.
    !!
    !! @ref metafor_fs::list_directory "list_directory" returns an array of
    !! these: the name of the entry, relative to the listed directory, and its
    !! kind. Join the name to the directory with @ref metafor_fs::join_path
    !! "join_path" to get a usable path.
    !!
    !! @section dir_entry_examples Examples
    !! @code{.f90}
    !!    type(dir_entry), allocatable :: entries(:)
    !!    integer :: stat
    !!    call list_directory('.', entries, stat)
    !!    print '(a)', pack([(entries(k)%name, k = 1, size(entries))], &
    !!                      entries%kind == ENTRY_DIR)  ! the subdirectories
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_fs
    type, public :: dir_entry
        character(len=:), allocatable :: name   !< The entry's name, without the directory.
        integer :: kind = ENTRY_OTHER           !< @ref metafor_fs::entry_file "ENTRY_FILE", @ref metafor_fs::entry_dir "ENTRY_DIR" or @ref metafor_fs::entry_other "ENTRY_OTHER".
    end type

    !> @cond
#ifdef _WIN32
    integer, parameter :: MAX_PATH = 260                            ! length of a name in `find_data`
    integer(c_intptr_t), parameter :: INVALID_HANDLE_VALUE = -1     ! `FindFirstFileA` failed
    integer(c_int32_t), parameter :: INVALID_FILE_ATTRIBUTES = -1   ! `GetFileAttributesA` failed
    integer(c_int32_t), parameter :: FILE_ATTRIBUTE_DIRECTORY = int(z'10', c_int32_t)
    integer(c_int32_t), parameter :: FILE_ATTRIBUTE_REPARSE_POINT = int(z'400', c_int32_t)   ! a link

    type, bind(c) :: find_data
        ! `WIN32_FIND_DATAA`: what `FindFirstFileA` and `FindNextFileA` return for an entry.
        integer(c_int32_t) :: attributes            ! `dwFileAttributes`: `FILE_ATTRIBUTE_*` bits
        integer(c_int32_t) :: times(6)              ! creation, last access and last write (`FILETIME`s)
        integer(c_int32_t) :: size_high, size_low   ! the size of a file
        integer(c_int32_t) :: reserved(2)           ! `dwReserved0`, `dwReserved1`
        character(kind=c_char) :: name(MAX_PATH)    ! `cFileName`: the name, NUL-terminated
        character(kind=c_char) :: short_name(14)    ! `cAlternateFileName`: the 8.3 name
    end type

    interface
        function find_first_file(pattern, data) bind(c, name='FindFirstFileA') result(handle)
            ! `FindFirstFileA`: start a listing of the entries matching `pattern`, with the first in
            ! `data`; `INVALID_HANDLE_VALUE` if nothing matches or the directory cannot be read.
            import :: c_char, c_intptr_t, find_data
            implicit none
            ! allow(C071)
            character(kind=c_char), intent(in) :: pattern(*)   ! a directory and a wildcard, NUL-terminated
            type(find_data), intent(out)       :: data             ! receives the first entry
            integer(c_intptr_t)                :: handle
        end function

        function find_next_file(handle, data) bind(c, name='FindNextFileA') result(ok)
            ! `FindNextFileA`: the next entry of the listing `handle` in `data`; 0 at the end.
            import :: c_int, c_intptr_t, find_data
            implicit none
            integer(c_intptr_t), value     :: handle               ! a listing started by `find_first_file`
            type(find_data), intent(out)   :: data             ! receives the entry
            integer(c_int)                 :: ok
        end function

        function find_close(handle) bind(c, name='FindClose') result(ok)
            ! `FindClose`: end the listing `handle`; nonzero on success.
            import :: c_int, c_intptr_t
            implicit none
            integer(c_intptr_t), value :: handle               ! a listing started by `find_first_file`
            integer(c_int)             :: ok
        end function

        function get_file_attributes(name) bind(c, name='GetFileAttributesA') result(attributes)
            ! `GetFileAttributesA`: the `FILE_ATTRIBUTE_*` bits of `name`, or `INVALID_FILE_ATTRIBUTES`.
            import :: c_char, c_int32_t
            implicit none
            ! allow(C071)
            character(kind=c_char), intent(in) :: name(*)      ! the path, NUL-terminated
            integer(c_int32_t)                 :: attributes
        end function

        function get_current_directory(size, buf) bind(c, name='GetCurrentDirectoryA') result(n)
            ! `GetCurrentDirectoryA`: write the current directory into `buf`, NUL-terminated; its length,
            ! or the size `buf` needs if it is too small, or 0 on failure.
            import :: c_char, c_int32_t
            implicit none
            integer(c_int32_t), value           :: size                  ! size of `buf` in bytes
            ! allow(C071)
            character(kind=c_char), intent(out) :: buf(*)      ! receives the path
            integer(c_int32_t)                  :: n
        end function
    end interface
#else
    integer, parameter :: NAME_OFFSETS(*) = [19, 21, 24, 8]   ! offsets of `d_name` to try
    integer, parameter :: TYPE_OFFSETS(*) = [18, 20, 20, -1]  ! matching offsets of `d_type` (-1: none)
    integer, parameter :: DT_UNKNOWN = 0, DT_DIR = 4, DT_REG = 8, DT_LNK = 10
    integer, parameter :: MAX_NAME = 1024

    integer, save :: layout = 0      ! index into NAME_OFFSETS once known

    interface
        function c_opendir(name) bind(c, name='opendir') result(dir)
            ! C `opendir`: open directory `name` for reading; a null pointer if it cannot be opened.
            import :: c_char, c_ptr
            implicit none
            ! allow(C071)
            character(kind=c_char), intent(in) :: name(*)   ! the path, NUL-terminated
            type(c_ptr)                        :: dir
        end function

        function c_readdir(dir) bind(c, name='readdir') result(entry)
            ! C `readdir`: the next `struct dirent` of `dir`, or a null pointer at the end.
            import :: c_ptr
            implicit none
            type(c_ptr), value :: dir                       ! a directory opened by `c_opendir`
            type(c_ptr)        :: entry
        end function

        function c_closedir(dir) bind(c, name='closedir') result(status)
            ! C `closedir`: close `dir`; 0 on success.
            import :: c_ptr, c_int
            implicit none
            type(c_ptr), value :: dir                       ! a directory opened by `c_opendir`
            integer(c_int)     :: status
        end function

        function c_getcwd(buf, size) bind(c, name='getcwd') result(p)
            ! C `getcwd`: write the current directory into `buf`, NUL-terminated; a null pointer if
            ! it does not fit or cannot be determined.
            import :: c_char, c_ptr, c_size_t
            implicit none
            ! allow(C071)
            character(kind=c_char), intent(out) :: buf(*)   ! receives the path
            integer(c_size_t), value            :: size                ! size of `buf` in bytes
            type(c_ptr)                         :: p
        end function
    end interface
#endif
    !> @endcond

contains

#ifdef _WIN32
    !> Lists the entries of a directory.
    !!
    !! The entries `.` and `..` are left out; the others come in the order the
    !! system returns them (not sorted). Each entry is classified as a file, a
    !! directory or something else; a link to a directory is
    !! @ref metafor_fs::entry_other "ENTRY_OTHER", so that a walk does not
    !! follow it. On POSIX systems, an entry whose system does not report its
    !! type is classified by trying to open it as a directory.
    !!
    !! @param[in] path
    !!   The directory to list.
    !! @param[out] entries
    !!   The entries; empty when `stat` is nonzero.
    !! @param[out] stat
    !!   0 on success; 1 when the directory cannot be read (or, on POSIX
    !!   systems, its entries cannot be decoded).
    !!
    !! @ingroup group_fs
    subroutine list_directory(path, entries, stat)
        character(len=*), intent(in)                :: path
        type(dir_entry), allocatable, intent(out)   :: entries(:)
        integer, intent(out)                        :: stat
        !private
        type(find_data) :: data
        type(dir_entry) :: e
        integer(c_intptr_t) :: handle
        integer :: status

        allocate(entries(0))
        handle = find_first_file(c_string(join_path(path, '*')), data)
        if (handle == INVALID_HANDLE_VALUE) then
            ! nothing matched: an error, unless `path` is a directory without entries (a drive root,
            ! which has no `.` and `..`)
            stat = merge(0, 1, is_directory(path))
            return
        end if
        stat = 0
        do
            e%name = f_string(data%name)
            if (e%name /= '.' .and. e%name /= '..') then
                if (iand(data%attributes, FILE_ATTRIBUTE_DIRECTORY) == 0) then
                    e%kind = ENTRY_FILE
                else if (iand(data%attributes, FILE_ATTRIBUTE_REPARSE_POINT) /= 0) then
                    e%kind = ENTRY_OTHER            ! a link to a directory, or a junction
                else
                    e%kind = ENTRY_DIR
                end if
                entries = [entries, e]
            end if
            if (find_next_file(handle, data) == 0) exit
        end do
        status = find_close(handle)
    end subroutine

    !> Determines whether a path names a directory.
    !!
    !! A link to a directory counts as a directory. On POSIX systems the test
    !! is whether the path can be opened as a directory, so an unreadable
    !! directory is reported as not one.
    !!
    !! @param[in] path
    !!   The path to test, absolute or relative to the current directory.
    !! @return `.true.` when `path` is an existing directory.
    !!
    !! @ingroup group_fs
    logical function is_directory(path)
        character(len=*), intent(in) :: path
        !private
        integer(c_int32_t) :: attrs   ! not `attributes`: tree-sitter (fortitude, codee) reads a CUDA statement

        attrs = get_file_attributes(c_string(path))
        is_directory = attrs /= INVALID_FILE_ATTRIBUTES .and. iand(attrs, FILE_ATTRIBUTE_DIRECTORY) /= 0
    end function

    !> Returns the current working directory of the process.
    !!
    !! @return The absolute path of the current directory, or `.` when it
    !!   cannot be determined (or is longer than 4095 characters).
    !!
    !! @ingroup group_fs
    function current_directory() result(path)
        character(len=:), allocatable :: path
        !private
        character(kind=c_char), allocatable :: buf(:)
        integer :: n

        allocate(buf(4096))
        n = get_current_directory(int(size(buf), c_int32_t), buf)
        if (n <= 0 .or. n >= size(buf)) then
            path = '.'
            return
        end if
        path = f_string(buf)
    end function
#else
    !> @cond
    ! POSIX versions of the procedures above (documented there).
    subroutine list_directory(path, entries, stat)
        character(len=*), intent(in)                :: path   ! the directory
        type(dir_entry), allocatable, intent(out)   :: entries(:)   ! the entries; empty if `stat` is nonzero
        integer, intent(out)                        :: stat        ! 0, or 1 if the listing failed
        !private
        type(c_ptr) :: dir, p
        type(dir_entry) :: e
        integer :: dtype, status

        allocate(entries(0))
        stat = 1
        if (layout == 0) call find_layout(path)
        if (layout == 0) return
        dir = c_opendir(c_string(path))
        if (.not. c_associated(dir)) return
        stat = 0
        do
            p = c_readdir(dir)
            if (.not. c_associated(p)) exit
            e%name = entry_name(p)
            if (e%name == '.' .or. e%name == '..') cycle
            dtype = DT_UNKNOWN
            if (TYPE_OFFSETS(layout) >= 0) dtype = byte_at(p, TYPE_OFFSETS(layout))
            select case (dtype)
            case (DT_DIR)
                e%kind = ENTRY_DIR
            case (DT_REG)
                e%kind = ENTRY_FILE
            case (DT_LNK)
                e%kind = merge(ENTRY_OTHER, ENTRY_FILE, is_directory(join_path(path, e%name)))
            case (DT_UNKNOWN)
                e%kind = merge(ENTRY_DIR, ENTRY_FILE, is_directory(join_path(path, e%name)))
            case default
                e%kind = ENTRY_OTHER
            end select
            entries = [entries, e]
        end do
        status = c_closedir(dir)
    end subroutine

    subroutine find_layout(path)
        ! Find the offset of `d_name` from the `.` and `..` entries of directory `path`.
        character(len=*), intent(in) :: path   ! a directory to list
        !private
        type(c_ptr) :: dir, p
        logical :: dot(size(NAME_OFFSETS)), dotdot(size(NAME_OFFSETS))
        integer :: k, status

        dir = c_opendir(c_string(path))
        if (.not. c_associated(dir)) return
        dot = .false.
        dotdot = .false.
        do
            p = c_readdir(dir)
            if (.not. c_associated(p)) exit
            do k = 1, size(NAME_OFFSETS)
                if (byte_at(p, NAME_OFFSETS(k)) /= iachar('.')) cycle
                if (byte_at(p, NAME_OFFSETS(k) + 1) == 0) dot(k) = .true.
                if (byte_at(p, NAME_OFFSETS(k) + 1) == iachar('.') .and. byte_at(p, NAME_OFFSETS(k) + 2) == 0) &
                        dotdot(k) = .true.
            end do
        end do
        status = c_closedir(dir)
        do k = 1, size(NAME_OFFSETS)
            if (dot(k) .and. dotdot(k)) then
                layout = k
                return
            end if
        end do
    end subroutine

    function entry_name(p) result(name)
        ! The NUL-terminated name in the directory entry at `p`.
        type(c_ptr), intent(in)       :: p        ! a `struct dirent` returned by `c_readdir`, with the layout known
        character(len=:), allocatable :: name
        !private
        character(kind=c_char), pointer :: raw(:)
        integer :: n, start

        start = NAME_OFFSETS(layout)
        call c_f_pointer(p, raw, [start + MAX_NAME])
        n = 0
        do while (n < MAX_NAME)
            if (raw(start + n + 1) == c_null_char) exit
            n = n + 1
        end do
        allocate(character(len=n) :: name)
        name = transfer(raw(start + 1:start + n), name)
    end function

    integer function byte_at(p, offset) result(b)
        ! The byte at `offset` in the memory at `p`, as a number from 0 to 255.
        type(c_ptr), intent(in) :: p        ! start of the memory
        integer, intent(in)     :: offset       ! in bytes, 0 for the first byte
        !private
        integer(c_int8_t), pointer :: raw(:)

        call c_f_pointer(p, raw, [offset + 1])
        b = iand(int(raw(offset + 1)), 255)
    end function

    logical function is_directory(path)
        ! True if `path` is a directory (or a link to one): if it can be opened as a directory.
        character(len=*), intent(in) :: path   ! the path to test
        !private
        type(c_ptr) :: dir
        integer :: status

        dir = c_opendir(c_string(path))
        is_directory = c_associated(dir)
        if (is_directory) status = c_closedir(dir)
    end function

    function current_directory() result(path)
        ! The current working directory, or `.` if it cannot be determined.
        character(len=:), allocatable :: path
        !private
        character(kind=c_char), allocatable :: buf(:)

        allocate(buf(4096))
        if (.not. c_associated(c_getcwd(buf, int(size(buf), c_size_t)))) then
            path = '.'
            return
        end if
        path = f_string(buf)
    end function
    !> @endcond
#endif

    !> Makes a path absolute.
    !!
    !! A relative path is prefixed with the current directory; a path that is
    !! already absolute (it starts with `/` or `\`, or with a drive letter
    !! such as `C:`) is returned unchanged. The path is not normalized: `.`
    !! and `..` components are kept.
    !!
    !! @param[in] path
    !!   A relative or absolute path.
    !! @return The absolute path.
    !!
    !! @ingroup group_fs
    function absolute_path(path) result(abs)
        character(len=*), intent(in)  :: path
        character(len=:), allocatable :: abs

        if (is_absolute(path)) then
            abs = path
        else if (path == '.') then
            abs = current_directory()
        else
            abs = join_path(current_directory(), path)
        end if
    end function

    !> @cond
    ! True if `path` starts with `/` or `\`, or has a drive letter such as `C:`.
    pure logical function is_absolute(path)
        character(len=*), intent(in) :: path   ! the path to test

        is_absolute = .false.
        if (len(path) == 0) return
        is_absolute = path(1:1) == '/' .or. path(1:1) == '\'
        if (len(path) >= 2) is_absolute = is_absolute .or. path(2:2) == ':'
    end function

    !> @endcond

    !> Returns the directory that contains a path.
    !!
    !! The last component of the path is removed, with the separator before
    !! it (`/a/b` for `/a/b/c`); both `/` and `\` separate components. The
    !! path is not resolved against the file system.
    !!
    !! @param[in] path
    !!   A file or directory path.
    !! @return The parent directory, or `''` when `path` has no parent
    !!   component.
    !!
    !! @ingroup group_fs
    pure function parent_directory(path) result(parent)
        character(len=*), intent(in)  :: path
        character(len=:), allocatable :: parent
        !private
        integer :: n, k

        n = len(path)
        do while (n > 1)                         ! ignore trailing separators
            if (index('/\', path(n:n)) == 0) exit
            n = n - 1
        end do
        k = scan(path(1:n), '/\', back=.true.)
        if (k == 0 .or. n <= 1) then
            parent = ''
        else if (k == 1) then
            parent = path(1:1)                   ! the root
        else if (k == 3 .and. path(2:2) == ':') then
            parent = path(1:3)                   ! a drive root, `C:\`
        else
            parent = path(1:k - 1)
        end if
    end function

    !> Joins a directory and a name into a path.
    !!
    !! The result is `dir/name`, without doubling a separator when `dir`
    !! already ends with one; a trailing `\` or `:` (a Windows drive) also
    !! counts as a separator. An empty `dir` gives `name`.
    !!
    !! @param[in] dir
    !!   The directory.
    !! @param[in] name
    !!   The name (or relative path) to append to it.
    !! @return The joined path.
    !!
    !! @ingroup group_fs
    pure function join_path(dir, name) result(path)
        character(len=*), intent(in)  :: dir, name
        character(len=:), allocatable :: path

        if (len(dir) == 0) then
            path = name
        else if (index('/\:', dir(len(dir):len(dir))) > 0) then
            path = dir // name
        else
            path = dir // '/' // name
        end if
    end function

    !> @cond
    pure function c_string(s) result(c)
        ! `s` as a NUL-terminated C string.
        character(len=*), intent(in) :: s   ! the Fortran string
        character(kind=c_char)       :: c(len(s) + 1)
        !private
        integer :: k

        do k = 1, len(s)
            c(k) = s(k:k)
        end do
        c(len(s) + 1) = c_null_char
    end function

    pure function f_string(c) result(s)
        ! The Fortran string in the NUL-terminated C string `c` (all of `c` if it has no NUL).
        character(kind=c_char), intent(in) :: c(:)   ! the C string
        character(len=:), allocatable      :: s
        !private
        integer :: n

        n = 0
        do while (n < size(c))
            if (c(n + 1) == c_null_char) exit
            n = n + 1
        end do
        allocate(character(len=n) :: s)
        s = transfer(c(1:n), s)
    end function
    !> @endcond

end module

! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_ast_dump AST dump
!! Prints a syntax tree as indented text, or as JSON.
!!
!! The dump shows one node per line: its kind, its name in double quotes,
!! then its decoded fields (base type, attribute bits, operator, ...). The
!! children of a node follow, indented by two spaces; nodes held in link
!! fields come first, each with the name of its field (`kind:`, `shape:`,
!! `extends:`, ...).
!!
!! Features:
!! - every node kind of @ref group_ast has a name (`MODULE`, `DECL`,
!!   `TYPEDEF`, ...);
!! - attribute and prefix bits are spelled out (`allocatable`, `pure`,
!!   `deferred`, ...);
!! - the output is deterministic, so it serves as a golden file in the
!!   tests;
!! - @ref metafor_ast_dump::dump_json "dump_json" writes the same tree as
!!   JSON, for other tools: one object per node with `kind`, `name`,
!!   `line`, `col`, `info` (the decoded fields), `links` and `kids`.
!!
!! @par Limitations
!! The dump is meant for people and tests, not for reading back.
!!
!! @section ast_dump_examples Examples
!!
!! 1. Dump the tree of a file:
!! @code{.f90}
!!    character(:), allocatable :: text
!!
!!    text = ''
!!    call dump_tree(parse_file('shapes.f90'), text)
!!    write (*, '(a)', advance='no') text
!!    ...
!! @endcode
!!
!! For a module with one derived type, the dump reads:
!! @code{.unparsed}
!! FILE
!!   MODULE "geometry"
!!     TYPEDEF "point_t"
!!       DECL real
!!         kind: NAME "dp"
!!         ENTITY "x"
!! ...
!! @endcode
!!
!! 2. Dump a subtree inside a larger report, indented and labelled:
!! @code{.f90}
!!    call dump_tree(nodes(entity)%a, text, indent=2, label='init')
!!    ...
!! @endcode
!!
!! 3. Write the tree as JSON:
!! @code{.f90}
!!    text = ''
!!    call dump_json(parse_file('shapes.f90'), text)
!!    ...
!! @endcode
!!
!! 4. Name a node kind or a base type in a message:
!! @code{.f90}
!!    print '(a)', kind_name(nodes(id)%kind)     ! TYPEDEF
!!    print '(a)', base_name(BASE_DOUBLE)        ! double precision
!!    ...
!! @endcode
module metafor_ast_dump
    use metafor_base, only: i8
    use metafor_ast
    use metafor_text_buffer, only: text_buffer
    implicit none
    private
    public :: dump_tree, dump_json, kind_name, base_name

    character(*), parameter :: LF = achar(10)

contains

    !> Returns the name of a node kind, as the dump prints it.
    !!
    !! @param[in] k
    !!   A node kind (`N_*` of @ref group_ast), or 0.
    !! @return The name in capitals without the `N_` prefix, such as
    !!   `TYPEDEF`; `NULL` for 0.
    !!
    !! @ingroup group_ast_dump
    function kind_name(k) result(s)
        integer, intent(in)       :: k
        character(:), allocatable :: s

        select case (k)
        case (0); s = 'NULL'
        case (N_INT); s = 'INT'
        case (N_REAL); s = 'REAL'
        case (N_LOGIC); s = 'LOGIC'
        case (N_STR); s = 'STR'
        case (N_NAME); s = 'NAME'
        case (N_UNARY); s = 'UNARY'
        case (N_BINARY); s = 'BINARY'
        case (N_CALL); s = 'CALL'
        case (N_KWARG); s = 'KWARG'
        case (N_RANGE); s = 'RANGE'
        case (N_ARRAY_CONS); s = 'ARRAY_CONS'
        case (N_IMPLIED_DO); s = 'IMPLIED_DO'
        case (N_SHAPE); s = 'SHAPE'
        case (N_SUBSTR); s = 'SUBSTR'
        case (N_COMPONENT); s = 'COMPONENT'
        case (N_PROGRAM); s = 'PROGRAM'
        case (N_IMPLICIT_NONE); s = 'IMPLICIT_NONE'
        case (N_DECL); s = 'DECL'
        case (N_ENTITY); s = 'ENTITY'
        case (N_ASSIGN); s = 'ASSIGN'
        case (N_IF); s = 'IF'
        case (N_ARM); s = 'ARM'
        case (N_DO); s = 'DO'
        case (N_DO_WHILE); s = 'DO_WHILE'
        case (N_DO_FOREVER); s = 'DO_FOREVER'
        case (N_EXIT); s = 'EXIT'
        case (N_CYCLE); s = 'CYCLE'
        case (N_PRINT); s = 'PRINT'
        case (N_STOP); s = 'STOP'
        case (N_CONTINUE); s = 'CONTINUE'
        case (N_CALL_STMT); s = 'CALL_STMT'
        case (N_ALLOCATE); s = 'ALLOCATE'
        case (N_DEALLOCATE); s = 'DEALLOCATE'
        case (N_RETURN); s = 'RETURN'
        case (N_USE); s = 'USE'
        case (N_ACCESS); s = 'ACCESS'
        case (N_SELECT); s = 'SELECT'
        case (N_CASE); s = 'CASE'
        case (N_READ); s = 'READ'
        case (N_TYPEDEF); s = 'TYPEDEF'
        case (N_WHERE); s = 'WHERE'
        case (N_IOCTL); s = 'IOCTL'
        case (N_CPLX); s = 'CPLX'
        case (N_CONTAINS); s = 'CONTAINS'
        case (N_BINDING); s = 'BINDING'
        case (N_ATTR); s = 'ATTR'
        case (N_DATA); s = 'DATA'
        case (N_DATA_SET); s = 'DATA_SET'
        case (N_INTERFACE); s = 'INTERFACE'
        case (N_GOTO); s = 'GOTO'
        case (N_ARITH_IF); s = 'ARITH_IF'
        case (N_BLOCK); s = 'BLOCK'
        case (N_ASSOCIATE); s = 'ASSOCIATE'
        case (N_PTR_ASSIGN); s = 'PTR_ASSIGN'
        case (N_NULLIFY); s = 'NULLIFY'
        case (N_SELECT_TYPE); s = 'SELECT_TYPE'
        case (N_TYPE_GUARD); s = 'TYPE_GUARD'
        case (N_SELECT_RANK); s = 'SELECT_RANK'
        case (N_RANK_CASE); s = 'RANK_CASE'
        case (N_COND); s = 'COND'
        case (N_MULTI); s = 'MULTI'
        case (N_DO_CONCURRENT); s = 'DO_CONCURRENT'
        case (N_LOCALITY); s = 'LOCALITY'
        case (N_COINDEX); s = 'COINDEX'
        case (N_SYNC); s = 'SYNC'
        case (N_LOCK); s = 'LOCK'
        case (N_EVENT); s = 'EVENT'
        case (N_FORALL); s = 'FORALL'
        case (N_FORALL_SPEC); s = 'FORALL_SPEC'
        case (N_FORALL_PUSH); s = 'FORALL_PUSH'
        case (N_FILE); s = 'FILE'
        case (N_MODULE); s = 'MODULE'
        case (N_FUNCTION); s = 'PROCEDURE'
        case (N_ARGLIST); s = 'ARGLIST'
        case (N_SUBMODULE); s = 'SUBMODULE'
        case (N_BLOCK_DATA); s = 'BLOCK_DATA'
        case (N_IMPORT); s = 'IMPORT'
        case (N_IMPLICIT); s = 'IMPLICIT'
        case (N_ENUM); s = 'ENUM'
        case (N_NAMELIST); s = 'NAMELIST'
        case (N_COMMON); s = 'COMMON'
        case (N_EQUIVALENCE); s = 'EQUIVALENCE'
        case (N_INCLUDE); s = 'INCLUDE'
        case (N_ENTRY); s = 'ENTRY'
        case (N_BIND); s = 'BIND'
        case (N_SKIPPED); s = 'SKIPPED'
        case default; s = 'KIND' // itoa(int(k, i8))
        end select
    end function

    !> Returns the Fortran name of a declared base type.
    !!
    !! @param[in] b
    !!   A base type (`BASE_*` of @ref group_ast), or 0.
    !! @return The name, such as `integer` or `double precision`; `''` for 0
    !!   and `base` followed by the number for an unknown value.
    !!
    !! @ingroup group_ast_dump
    function base_name(b) result(s)
        integer, intent(in)       :: b
        character(:), allocatable :: s

        select case (b)
        case (0); s = ''
        case (BASE_INTEGER); s = 'integer'
        case (BASE_REAL); s = 'real'
        case (BASE_LOGICAL); s = 'logical'
        case (BASE_DOUBLE); s = 'double precision'
        case (BASE_CHARACTER); s = 'character'
        case (BASE_DERIVED); s = 'derived'
        case (BASE_COMPLEX); s = 'complex'
        case (BASE_DCOMPLEX); s = 'double complex'
        case (BASE_IMPLICIT); s = 'implicit'
        case (BASE_PROCEDURE); s = 'procedure'
        case default; s = 'base' // itoa(int(b, i8))
        end select
    end function

    !> Appends the dump of a subtree to a text.
    !!
    !! Each node takes one line ending with a newline, indented by two
    !! spaces per level below `indent`.
    !!
    !! @param[in] id
    !!   The root of the subtree, or 0 (dumped as `NULL`).
    !! @param[inout] text
    !!   The text the dump is appended to; it must be allocated.
    !! @param[in] indent
    !!   The level of the root (optional, default 0).
    !! @param[in] label
    !!   A label printed before the root, followed by `": "` (optional).
    !!
    !! @ingroup group_ast_dump
    subroutine dump_tree(id, text, indent, label)
        integer, intent(in)                      :: id
        character(:), allocatable, intent(inout) :: text
        integer, intent(in), optional            :: indent
        character(*), intent(in), optional       :: label
        !private
        type(text_buffer) :: buf
        integer :: ind

        ind = 0
        if (present(indent)) ind = indent
        if (present(label)) then
            call dump_node(id, buf, ind, label)
        else
            call dump_node(id, buf, ind)
        end if
        call buf%append_to(text)
    end subroutine

    !> Appends the JSON of a subtree to a text.
    !!
    !! Each node is an object with its kind, its name when it has one, its
    !! line and column, `info` (the decoded fields the text dump prints after
    !! the name), `links` (the nodes held in link fields, by field name) and
    !! `kids`; empty members are left out. The text ends with a newline.
    !!
    !! @param[in] id
    !!   The root of the subtree, or 0 (written `null`).
    !! @param[inout] text
    !!   The text the JSON is appended to; it must be allocated.
    !!
    !! @ingroup group_ast_dump
    subroutine dump_json(id, text)
        integer, intent(in)                      :: id
        character(:), allocatable, intent(inout) :: text
        !private
        type(text_buffer) :: buf

        call json_node(id, buf, 0)
        call buf%put(LF)
        call buf%append_to(text)
    end subroutine

    recursive subroutine json_node(id, buf, ind)
        integer, intent(in)              :: id
        type(text_buffer), intent(inout) :: buf
        integer, intent(in)              :: ind
        !private
        character(11) :: labels(8)
        integer :: links(8), k, nl
        character(:), allocatable :: pad, info

        if (id == 0) then
            call buf%put('null')
            return
        end if
        pad = repeat('  ', ind + 1)
        associate(n => nodes(id))
            call buf%put('{' // LF // pad // '"kind": "' // kind_name(n%kind) // '"')
            if (allocated(n%name)) then
                if (len(n%name) > 0) call buf%put(', "name": ' // json_string(n%name))
            end if
            if (n%line > 0) call buf%put(', "line": ' // itoa(int(n%line, i8)) // ', "col": ' // itoa(int(n%col, i8)))
            info = trim(adjustl(details(id)))
            if (info /= '') call buf%put(', "info": ' // json_string(info))
            call node_links(id, labels, links, nl)
            if (nl > 0) then
                call buf%put(',' // LF // pad // '"links": {')
                do k = 1, nl
                    if (k > 1) call buf%put(',')
                    call buf%put(LF // pad // '  "' // trim(labels(k)) // '": ')
                    call json_node(links(k), buf, ind + 2)
                end do
                call buf%put(LF // pad // '}')
            end if
            if (n%nk > 0) then
                call buf%put(',' // LF // pad // '"kids": [')
                do k = 1, n%nk
                    if (k > 1) call buf%put(',')
                    call buf%put(LF // pad // '  ')
                    call json_node(n%kids(k), buf, ind + 2)
                end do
                call buf%put(LF // pad // ']')
            end if
            call buf%put(LF // repeat('  ', ind) // '}')
        end associate
    end subroutine

    ! A JSON string: quotes, backslashes and control characters escaped.
    function json_string(x) result(s)
        character(*), intent(in)  :: x
        character(:), allocatable :: s
        !private
        character(*), parameter :: HEX = '0123456789abcdef'
        integer :: i, c

        s = '"'
        do i = 1, len(x)
            c = iachar(x(i:i))
            select case (c)
            case (34); s = s // '\"'
            case (92); s = s // '\\'
            case (9); s = s // '\t'
            case (10); s = s // '\n'
            case (13); s = s // '\r'
            case (0:8, 11:12, 14:31, 127)
                s = s // '\u00' // HEX(c / 16 + 1:c / 16 + 1) // HEX(mod(c, 16) + 1:mod(c, 16) + 1)
            case default; s = s // x(i:i)
            end select
        end do
        s = s // '"'
    end function

    recursive subroutine dump_node(id, buf, ind, label)
        integer, intent(in)                :: id
        type(text_buffer), intent(inout)   :: buf
        integer, intent(in)                :: ind
        character(*), intent(in), optional :: label
        !private
        character(11) :: labels(8)
        integer :: links(8), k, nl
        character(:), allocatable :: line

        line = repeat('  ', ind)
        if (present(label)) line = line // label // ': '
        if (id == 0) then
            call buf%put(line // 'NULL' // LF)
            return
        end if
        associate(n => nodes(id))
            line = line // kind_name(n%kind)
            if (allocated(n%name)) then
                if (len(n%name) > 0) line = line // ' "' // n%name // '"'
            end if
            line = line // details(id)
            call buf%put(line // LF)
            call node_links(id, labels, links, nl)
            do k = 1, nl
                call dump_node(links(k), buf, ind + 1, trim(labels(k)))
            end do
            do k = 1, n%nk
                call dump_node(n%kids(k), buf, ind + 1)
            end do
        end associate
    end subroutine

    ! The nodes a node holds in its link fields, with the names of the
    ! fields: the dumps print them before the kids.
    subroutine node_links(id, labels, links, nl)
        integer, intent(in)        :: id
        character(11), intent(out) :: labels(8)
        integer, intent(out)       :: links(8), nl

        nl = 0
        associate(n => nodes(id))
            select case (n%kind)
            case (N_TYPEDEF)
                call link('extends', n%a)
                call link('params', n%b)
            case (N_FUNCTION)
                call link('args', n%a)
                call link('result', n%b)
                call link('type', n%d)
                call link('bind', n%e)
            case (N_DECL)
                if (n%op == BASE_DERIVED) then
                    call link('params', n%a)
                else
                    call link('kind', n%a)
                end if
                call link('dimension', n%b)
                call link('len', n%c)
                call link('codimension', n%d)
                call link('bind', n%e)
                call link('pass', n%f)
            case (N_ENTITY)
                call link('init', n%a)
                call link('shape', n%b)
                call link('coshape', n%c)
                call link('len', n%d)
            case (N_BINDING)
                call link('procedure', n%a)
                call link('pass', n%b)
                call link('interface', n%c)
            case (N_SUBMODULE)
                call link('ancestor', n%a)
                call link('parent', n%b)
            case (N_ATTR)
                call link('bind', n%a)
            case (N_ENUM)
                call link('bind', n%e)
            case (N_ENTRY)
                call link('args', n%a)
                call link('result', n%b)
                call link('bind', n%e)
            case (N_BIND)
                call link('name', n%a)
            case (N_SELECT_RANK)
                call link('selector', n%a)
                call link('associate', n%c)
            case (N_RANK_CASE)
                call link('rank', n%a)
            case (N_KWARG)
                if (n%b /= 0) then
                    call link('repeat', n%a)
                    call link('value', n%b)
                else
                    call link('value', n%a)
                end if
            case (N_STR, N_LOGIC)
                call link('kind', n%a)
            case (N_NAME)
                call link('a', n%a)
                call link('b', n%b)
            case (N_DO_CONCURRENT)
                call link('header', n%a)
                call link('mask', n%b)
                call link('locality', n%c)
            case (N_COINDEX)
                call link('designator', n%a)
            case (N_SYNC)
                call link('images', n%a)
            case (N_LOCK, N_EVENT)
                call link('variable', n%a)
            case (N_CALL)
                call link('params', n%d)
            case (N_RANGE, N_FORALL_SPEC)
                if (n%kind == N_FORALL_SPEC .and. n%ival == 1) then
                    ! A typed header, (integer(k) :: i = ...).
                    call link('kind', n%b)
                    return
                end if
                call link('lo', n%a)
                call link('hi', n%b)
                call link('stride', n%c)
            case (N_IMPLICIT_NONE, N_IMPLICIT, N_EQUIVALENCE, N_INCLUDE, N_SKIPPED, N_INT, N_REAL, &
                        N_ACCESS, N_USE, N_IMPORT, N_NAMELIST, N_COMMON, N_INTERFACE, N_MODULE, N_FILE, N_PROGRAM, &
                        N_BLOCK_DATA, N_CONTAINS, N_ARGLIST, N_SHAPE)
                continue
            case default
                call link('a', n%a)
                call link('b', n%b)
                call link('c', n%c)
                call link('d', n%d)
                call link('e', n%e)
                call link('f', n%f)
            end select
            call link('branches', n%branches)
            call link('modes', n%modes)
        end associate
    contains
        subroutine link(what, child)
            character(*), intent(in) :: what
            integer, intent(in)      :: child

            if (child == 0) return
            nl = nl + 1
            labels(nl) = what
            links(nl) = child
        end subroutine
    end subroutine

    ! The decoded fields of a node, after its kind and name.
    function details(id) result(s)
        integer, intent(in)       :: id
        character(:), allocatable :: s

        s = ''
        associate(n => nodes(id))
            select case (n%kind)
            case (N_DECL)
                s = ' ' // base_name(n%op) // flags(n%ival, [DECL_PARAMETER, DECL_ALLOCATABLE, DECL_INTENT_IN, &
                        DECL_INTENT_OUT, DECL_INTENT_INOUT, DECL_PRIVATE, DECL_PUBLIC, DECL_OPTIONAL, DECL_LEN_STAR, &
                        DECL_LEN_COLON, DECL_PROTECTED, DECL_SAVE, DECL_CLASS, DECL_EXTERNAL, DECL_POINTER, DECL_TARGET, &
                        DECL_NOPASS, DECL_PASS, DECL_VALUE, DECL_VOLATILE, DECL_ASYNCHRONOUS, DECL_CONTIGUOUS, &
                        DECL_BIND_C, DECL_KIND, DECL_LEN, DECL_INTRINSIC], &
                        [character(13) :: 'parameter', 'allocatable', 'intent(in)', 'intent(out)', 'intent(inout)', &
                        'private', 'public', 'optional', 'len=*', 'len=:', 'protected', 'save', 'class', 'external', &
                        'pointer', 'target', 'nopass', 'pass', 'value', 'volatile', 'asynchronous', 'contiguous', &
                        'bind(c)', 'kind', 'len', 'intrinsic'])
            case (N_ENTITY)
                if (n%ival == 1) s = s // ' [=>]'
                if (n%op == DECL_LEN_STAR) s = s // ' [len=*]'
                if (n%op == DECL_LEN_COLON) s = s // ' [len=:]'
            case (N_FUNCTION)
                select case (n%op)
                case (PROC_FUNCTION); s = ' function'
                case (PROC_SUBROUTINE); s = ' subroutine'
                case default; s = ' module-procedure'
                end select
                if (n%c /= 0) s = s // ' ' // base_name(n%c)
                s = s // flags(n%ival, [FN_PURE, FN_ELEMENTAL, FN_RECURSIVE, FN_IMPURE, FN_MODULE, FN_SIMPLE, &
                        FN_NON_RECURSIVE], &
                        [character(13) :: 'pure', 'elemental', 'recursive', 'impure', 'module', 'simple', &
                        'non_recursive'])
            case (N_TYPEDEF)
                s = flags(int(n%op, i8), [TYPE_ABSTRACT, TYPE_BIND_C, TYPE_SEQUENCE], &
                        [character(8) :: 'abstract', 'bind(c)', 'sequence'])
                if (n%ival == 1) s = s // ' private'
                if (n%ival == 2) s = s // ' public'
                if (n%c == 1) s = s // ' [private components]'
                if (n%d == 1) s = s // ' [private bindings]'
            case (N_BINDING)
                s = flags(n%ival, [BIND_NOPASS, BIND_DEFERRED, BIND_GENERIC, BIND_FINAL, BIND_NON_OVERRIDABLE, &
                        BIND_PRIVATE, BIND_PUBLIC, BIND_PASS], &
                        [character(15) :: 'nopass', 'deferred', 'generic', 'final', 'non_overridable', 'private', &
                        'public', 'pass'])
            case (N_INTERFACE)
                if (n%op == IFACE_ABSTRACT) s = ' abstract'
                if (n%op == IFACE_GENERIC_STMT) s = ' generic-statement'
                s = s // access(n%ival)
            case (N_ENUM)
                if (n%op == 1) then
                    s = ' enumeration-type' // access(n%ival)
                else
                    s = ' bind(c)'
                end if
            case (N_IMPORT)
                select case (int(n%ival))
                case (IMPORT_NONE); s = ' none'
                case (IMPORT_ALL); s = ' all'
                case (IMPORT_ONLY); s = ' only'
                end select
            case (N_IMPLICIT_NONE)
                s = flags(n%ival, [IMPLICIT_TYPE, IMPLICIT_EXTERNAL], [character(8) :: 'type', 'external'])
            case (N_ACCESS)
                s = merge(' private', ' public ', n%ival == 1)
                s = trim(s)
            case (N_USE)
                if (n%op == 1) s = s // ' intrinsic'
                if (n%ival == 1) s = s // ' only'
            case (N_RANGE)
                if (n%ival == 1) s = ' *'
                if (n%ival == 2) s = ' ..'
            case (N_INT)
                if (n%ival == 1) s = ' boz'
            case (N_LOGIC)
                s = merge(' .true. ', ' .false.', n%ival == 1)
                s = trim(s)
            case (N_UNARY, N_BINARY)
                s = ' ' // op_name(n%op)
            case (N_ARRAY_CONS)
                if (n%op /= 0) s = ' ' // base_name(n%op)
            case (N_RANK_CASE)
                select case (n%op)
                case (2); s = ' *'
                case (3); s = ' default'
                end select
            case (N_LOCALITY)
                if (n%ival == 1) s = ' default(none)'
            case (N_BLOCK)
                if (n%ival == 2) s = ' critical'
            case (N_SYNC)
                select case (n%op)
                case (1); s = ' all'
                case (2); s = ' images'
                case (3); s = ' memory'
                end select
                if (n%ival == 1) s = s // ' *'
            case (N_LOCK)
                s = merge(' lock  ', ' unlock', n%op == 1)
                s = trim(s)
            case (N_EVENT)
                s = merge(' post', ' wait', n%op == 1)
            case (N_PROGRAM, N_MODULE, N_FILE, N_ARGLIST, N_SHAPE, N_NAME, N_KWARG, N_CALL, N_STR, N_REAL, &
                        N_COMPONENT, N_CONTAINS, N_ATTR, N_SUBMODULE, N_BLOCK_DATA, N_BIND, N_SKIPPED, N_INCLUDE, &
                        N_NAMELIST, N_COMMON, N_ENTRY, N_IMPLICIT, N_EQUIVALENCE)
                ! (A REDUCE variable of DO CONCURRENT has an op too: its ival is
                ! LOC_REDUCE.)
                if (n%kind == N_NAME .and. n%op == 1 .and. n%ival /= LOC_REDUCE) s = ' class'
                if (n%kind == N_NAME .and. n%ival == LOC_REDUCE) s = ' reduce(' // reduce_name(n%op) // ')'
                if (n%kind == N_NAME .and. n%ival /= 0) s = s // ' ival=' // itoa(n%ival)
                if (n%kind == N_ATTR .and. n%ival /= 0) s = s // ' ival=' // itoa(n%ival)
            case default
                if (n%op /= 0) s = s // ' op=' // itoa(int(n%op, i8))
                if (n%ival /= 0) s = s // ' ival=' // itoa(n%ival)
            end select
            if (n%label /= 0) s = s // ' label=' // itoa(int(n%label, i8))
        end associate
    end function

    function flags(bits, values, names) result(s)
        integer(i8), intent(in)   :: bits
        integer, intent(in)       :: values(:)
        character(*), intent(in)  :: names(:)
        character(:), allocatable :: s
        !private
        integer :: k

        s = ''
        do k = 1, size(values)
            if (iand(bits, int(values(k), i8)) /= 0) s = s // ' ' // trim(names(k))
        end do
    end function

    function access(ival) result(s)
        integer(i8), intent(in)   :: ival
        character(:), allocatable :: s

        s = ''
        if (iand(ival, int(DECL_PUBLIC, i8)) /= 0) s = ' public'
        if (iand(ival, int(DECL_PRIVATE, i8)) /= 0) s = ' private'
    end function

    ! The operation of a REDUCE locality: an operator or an intrinsic.
    function reduce_name(op) result(s)
        integer, intent(in)       :: op
        character(:), allocatable :: s

        select case (op)
        case (RED_MAX); s = 'max'
        case (RED_MIN); s = 'min'
        case (RED_IAND); s = 'iand'
        case (RED_IOR); s = 'ior'
        case (RED_IEOR); s = 'ieor'
        case default; s = op_name(op)
        end select
    end function

    function op_name(op) result(s)
        integer, intent(in)       :: op
        character(:), allocatable :: s

        select case (op)
        case (OP_ADD); s = '+'
        case (OP_SUB); s = '-'
        case (OP_MUL); s = '*'
        case (OP_DIV); s = '/'
        case (OP_POW); s = '**'
        case (OP_EQ); s = '=='
        case (OP_NE); s = '/='
        case (OP_LT); s = '<'
        case (OP_LE); s = '<='
        case (OP_GT); s = '>'
        case (OP_GE); s = '>='
        case (OP_AND); s = '.and.'
        case (OP_OR); s = '.or.'
        case (OP_EQV); s = '.eqv.'
        case (OP_NEQV); s = '.neqv.'
        case (OP_NOT); s = '.not.'
        case (OP_NEG); s = 'neg'
        case (OP_PLUS); s = 'plus'
        case (OP_CONCAT); s = '//'
        case (OP_DEFINED); s = 'defined'
        case default; s = 'op' // itoa(int(op, i8))
        end select
    end function

    function itoa(i) result(s)
        integer(i8), intent(in)   :: i
        character(:), allocatable :: s
        !private
        character(24) :: buf

        write(buf, '(i0)') i
        s = trim(buf)
    end function

end module

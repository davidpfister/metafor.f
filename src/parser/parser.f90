! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_parser Parser
!! Parses free-form Fortran source into a syntax tree.
!!
!! The parser reads the tokens of @ref group_lexer and builds the nodes of
!! @ref group_ast by recursive descent. The root of a file is an `N_FILE`
!! node whose children are its program units in source order: modules,
!! submodules, block data, external procedures and at most one main
!! program.
!!
!! Features:
!! - Fortran 2023 syntax: modules and submodules, derived types with
!!   type-bound procedures and parameters, interfaces and generics,
!!   enumerations, coarrays, `BIND(C)`, and the executable constructs;
!! - specification-only parsing (@ref metafor_parser::spec_only
!!   "spec_only"), which skips the executable statements of each unit;
!! - FORMAT statements resolved: an I/O statement that refers to a FORMAT by
!!   label holds the format as a string;
!! - errors reported through @ref group_base, located by line and column.
!!
!! @par Design decisions
!! metafor only needs declarations, so with @ref metafor_parser::spec_only
!! "spec_only" set the parser skips executable statements and marks them
!! with an `N_SKIPPED` node: a construct it does not know in a procedure
!! body cannot make the file fail. Helpers that create nodes may grow the
!! node array, so each result is stored in a local variable before it is
!! written into another node.
!!
!! @par Limitations
!! Only free-form source is accepted; fixed form is not supported.
!! Preprocessor directives and macros are not expanded: run the
!! preprocessor first if a file depends on them. The parser state is held
!! in module variables, so it parses one file at a time and is not
!! thread-safe.
!!
!! @section parser_examples Examples
!!
!! 1. Parse source text:
!! @code{.f90}
!!    integer :: root
!!
!!    root = parse_source('module m' // achar(10) // 'end module' // achar(10))
!!    print '(a)', nodes(kid(root, 1))%name       ! m
!!    ...
!! @endcode
!!
!! 2. Parse the declarations of files, going on after an error:
!! @code{.f90}
!!    recover = .true.
!!    spec_only = .true.
!!    do k = 1, size(files)
!!        call clear_diags()
!!        root = parse_file(files(k))
!!        if (failing) then
!!            print '(a,": ",a)', files(k), diags(1)%msg
!!            cycle
!!        end if
!!        call build_file(model, root, files(k))
!!    end do
!!    ...
!! @endcode
module metafor_parser
    use metafor_base, only: die, &
            EXIT_SOURCE_ERROR, &
            i8, &
            failing, &
            set_source_name
    use metafor_lexer
    use metafor_ast
    implicit none
    private
    public :: parse_source, parse_file

    !> Whether to parse only the specification part of each unit.
    !!
    !! When `.true.`, the executable statements of programs and procedures
    !! are skipped rather than parsed, and an `N_SKIPPED` node records the
    !! line and column of the first one: only declarations need to be
    !! understood. The default is `.false.` (parse everything).
    !!
    !! @ingroup group_parser
    logical, public :: spec_only = .false.

    type(token_list) :: tl
    integer :: p
    ! Depth of (/ ... /) constructors, where "/)" ends the constructor rather
    ! than continuing a division.
    integer :: slash_depth = 0

    ! Statement heads that end a block.
    integer, parameter :: S_NONE = 0, S_END_PROGRAM = 1, S_END_DO = 2, S_END_IF = 3, &
            S_ELSE = 4, S_ELSE_IF = 5, S_END = 6, S_END_FUNCTION = 7, &
            S_END_MODULE = 8, S_CONTAINS = 9, S_END_SUBROUTINE = 10, S_CASE = 11, &
            S_END_SELECT = 12, S_END_TYPE = 13, S_ELSEWHERE = 14, S_END_WHERE = 15, &
            S_END_INTERFACE = 16, S_END_BLOCK = 17, S_END_ASSOCIATE = 18, S_GUARD = 19, &
            S_END_FORALL = 20, S_END_SUBMODULE = 21, S_END_PROCEDURE = 22, S_END_ENUM = 23, &
            S_END_BLOCK_DATA = 24, S_END_OTHER = 25, S_RANK = 26, S_END_CRITICAL = 27

    ! Inside the CONTAINS part of a program or procedure.
    integer :: internal_depth = 0

    ! The label of an END IF or END SELECT just parsed, for a CONTINUE after
    ! the construct; the label that ended a labeled DO, for loops sharing it.
    integer :: block_end_label = 0, shared_end = 0

    ! FORMAT statements, and the I/O statements that refer to them by label,
    ! of the program units being parsed (a procedure's internal procedures
    ! are above it). When a unit ends, each reference becomes an N_STR node
    ! holding the format, so later stages see a format given as a string.
    type :: format_ref
        integer :: label = 0, node = 0, line = 0, col = 0
        character(:), allocatable :: text
    end type
    type(format_ref), allocatable :: fmt_defs(:), fmt_refs(:)
    integer :: nfmt_defs = 0, nfmt_refs = 0

contains

    !> Parses free-form source text into a syntax tree.
    !!
    !! Program units may come in any order, and a file need not have a main
    !! program. On an error the parser calls @ref metafor_base::die "die":
    !! by default the process ends; in recover mode the error is recorded,
    !! @ref metafor_base::failing "failing" is set and the parse stops,
    !! leaving the tree incomplete.
    !!
    !! @param[in] src
    !!   The source text, with lines separated by newlines.
    !! @return The `N_FILE` node of the text.
    !!
    !! @ingroup group_parser
    integer function parse_source(src) result(root)
        character(*), intent(in) :: src
        !private
        integer :: u
        logical :: have_program

        failing = .false.
        slash_depth = 0
        internal_depth = 0
        block_end_label = 0
        shared_end = 0
        nfmt_defs = 0
        nfmt_refs = 0
        call tokenize(src, tl)
        p = 1
        root = new_node(N_FILE, 1, 1)
        have_program = .false.
        do
            if (failing) exit
            call skip_eos()
            if (failing) exit
            if (tk(0) == T_EOF) exit
            ! A label on the first statement of a unit: nothing branches to it.
            u = read_label()
            if (is_word(0, 'module') .and. tk(1) == T_NAME .and. tk(2) == T_EOS) then
                u = parse_module()
            else if (is_word(0, 'submodule') .and. is_op(1, '(')) then
                u = parse_module()
            else if ((is_word(0, 'block') .and. is_word(1, 'data')) .or. is_word(0, 'blockdata')) then
                u = parse_block_data()
            else if (starts_procedure()) then
                ! An external procedure.
                u = parse_function()
            else if (is_word(0, 'include') .and. tk(1) == T_STR .and. tk(2) == T_EOS) then
                ! An INCLUDE line between program units.
                u = parse_statement()
            else
                if (have_program) call error_here('only one main program is allowed; text follows END PROGRAM')
                u = parse_program()
                have_program = .true.
            end if
            call add_kid(root, u)
        end do
    end function

    !> Reads a source file and parses it.
    !!
    !! The file name becomes the source name of the diagnostics (see
    !! @ref metafor_base::set_source_name "set_source_name"), then the text
    !! is parsed as by @ref metafor_parser::parse_source "parse_source".
    !!
    !! @param[in] path
    !!   The path of the file.
    !! @return The `N_FILE` node of the file; 0 when the file cannot be
    !!   opened or read, which is reported as a parse error.
    !!
    !! @ingroup group_parser
    integer function parse_file(path) result(root)
        character(*), intent(in) :: path
        !private
        character(:), allocatable :: text
        integer :: u, ios, n

        root = 0
        call set_source_name(path)
        open(newunit=u, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
        if (ios /= 0) then
            failing = .false.
            call die(0, 0, 'cannot open the file', EXIT_SOURCE_ERROR)
            return
        end if
        inquire(unit = u, size=n)
        allocate(character(max(n, 0)) :: text)
        if (n > 0) read(u, iostat=ios) text
        close(u)
        if (ios /= 0) then
            failing = .false.
            call die(0, 0, 'cannot read the file', EXIT_SOURCE_ERROR)
            return
        end if
        root = parse_source(text)
    end function

    ! Whether the statement here starts a function or subroutine: prefixes
    ! (types, PURE, RECURSIVE, MODULE, ...) then FUNCTION or SUBROUTINE and a name.
    logical function starts_procedure()
        !private
        integer :: j

        starts_procedure = .false.
        if (tk(0) /= T_NAME) return
        select case (tx(0))
        case ('function', 'subroutine', 'pure', 'elemental', 'impure', 'recursive', 'non_recursive', 'integer', &
                    'real', 'logical', 'double', 'doubleprecision', 'complex', 'doublecomplex', 'character', 'type', &
                    'class', 'module', 'simple')
        case default
            return
        end select
        if (is_word(0, 'module') .and. is_word(1, 'procedure')) return
        j = 0
        do while (tk(j) /= T_EOS .and. tk(j) /= T_EOF)
            if (is_op(j, '::') .or. is_op(j, '=')) return
            if (is_op(j, '(')) then
                j = after_parens(j)
                cycle
            end if
            if ((is_word(j, 'function') .or. is_word(j, 'subroutine')) .and. tk(j + 1) == T_NAME) then
                starts_procedure = .true.
                return
            end if
            j = j + 1
        end do
    end function

    ! MODULE name or SUBMODULE (ancestor[:parent]) name; specification
    ! statements; [CONTAINS procedures]; END [MODULE | SUBMODULE [name]].
    recursive integer function parse_module() result(m)
        !private
        integer :: stop_at, f, x
        logical :: is_sub
        character(:), allocatable :: mname, what

        is_sub = is_word(0, 'submodule')
        if (is_sub) then
            what = 'SUBMODULE'
            m = new_node(N_SUBMODULE, cur_line(), cur_col())
            p = p + 1
            call expect_op('(')
            x = new_node(N_NAME, cur_line(), cur_col())
            nodes(x)%name = expect_name('an ancestor module name')
            nodes(m)%a = x
            if (is_op(0, ':')) then
                p = p + 1
                x = new_node(N_NAME, cur_line(), cur_col())
                nodes(x)%name = expect_name('a parent submodule name')
                nodes(m)%b = x
            end if
            call expect_op(')')
            mname = expect_name('a submodule name')
        else
            what = 'MODULE'
            m = new_node(N_MODULE, cur_line(), cur_col())
            p = p + 1
            mname = expect_name('a module name')
        end if
        nodes(m)%name = mname
        call expect_eos()
        call parse_block(m, stop_at)
        if (failing) return
        call normalize_spec(m, 0)
        if (stop_at == S_CONTAINS) then
            p = p + 1
            call expect_eos()
            do
                if (failing) exit
                call skip_eos()
                if (failing) return
                if (tk(0) == T_EOF) then
                    call error_here('unexpected end of file: missing END ' // what)
                    return
                end if
                f = read_label()
                stop_at = block_end()
                if (stop_at == S_END_MODULE .or. stop_at == S_END_SUBMODULE .or. stop_at == S_END) exit
                if (stop_at /= S_NONE) then
                    call stray_end(stop_at)
                    return
                end if
                f = parse_contained()
                call add_kid(m, f)
            end do
        end if
        if (failing) return
        if (stop_at == S_END_PROGRAM) call error_here('expected END ' // what)
        if (is_sub .and. stop_at == S_END_MODULE) call error_here('expected END SUBMODULE')
        if (.not. is_sub .and. stop_at == S_END_SUBMODULE) call error_here('expected END MODULE')
        if (stop_at /= S_END_MODULE .and. stop_at /= S_END_SUBMODULE .and. stop_at /= S_END) call stray_end(stop_at)
        if (failing) return
        ! END [MODULE | SUBMODULE [name]]
        if (is_word(0, 'endmodule') .or. is_word(0, 'endsubmodule')) then
            p = p + 1
        else if (is_word(1, 'module') .or. is_word(1, 'submodule')) then
            p = p + 2
        else
            p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= mname) call error_here('END ' // what // ' name "' // tx(0) // '" does not match "' // mname // '"')
            p = p + 1
        end if
        call expect_eos()
    end function

    ! A procedure after CONTAINS in a module or submodule: a function, a
    ! subroutine, or the body of a separate module procedure.
    recursive integer function parse_contained() result(f)
        f = 0
        if (is_word(0, 'include') .and. tk(1) == T_STR) then
            f = parse_statement()
        else if (is_word(0, 'module') .and. is_word(1, 'procedure')) then
            f = parse_mp_body()
        else if (starts_procedure()) then
            f = parse_function()
        else
            call error_here('expected a FUNCTION, SUBROUTINE or MODULE PROCEDURE' // found())
        end if
    end function

    ! MODULE PROCEDURE name, body, [CONTAINS ...], END [PROCEDURE [name]]: the
    ! body of a separate module procedure declared by an interface.
    recursive integer function parse_mp_body() result(f)
        !private
        integer :: stop_at, args, d0, r0
        character(:), allocatable :: fname

        d0 = nfmt_defs
        r0 = nfmt_refs
        f = new_node(N_FUNCTION, cur_line(), cur_col())
        nodes(f)%op = PROC_MODULE_PROCEDURE
        nodes(f)%ival = FN_MODULE
        p = p + 2
        fname = expect_name('a procedure name')
        nodes(f)%name = fname
        args = new_node(N_ARGLIST, cur_line(), cur_col())
        nodes(f)%a = args
        call expect_eos()
        call parse_block(f, stop_at)
        if (failing) return
        call normalize_spec(f, 0)
        if (stop_at == S_CONTAINS) then
            call parse_internals(f)
            if (failing) return
            stop_at = block_end()
        end if
        if (stop_at /= S_END_PROCEDURE .and. stop_at /= S_END) then
            call error_here('expected END PROCEDURE')
            return
        end if
        if (is_word(0, 'endprocedure')) then
            p = p + 1
        else
            p = p + 1
            if (is_word(0, 'procedure')) p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= fname) call error_here('END PROCEDURE name "' // tx(0) // '" does not match "' // fname // '"')
            p = p + 1
        end if
        call expect_eos()
        call resolve_formats(d0, r0)
    end function

    ! BLOCK DATA [name], specification statements, END [BLOCK DATA [name]].
    integer function parse_block_data() result(b)
        !private
        integer :: stop_at
        character(:), allocatable :: bname

        b = new_node(N_BLOCK_DATA, cur_line(), cur_col())
        if (is_word(0, 'blockdata')) then
            p = p + 1
        else
            p = p + 2
        end if
        bname = ''
        if (tk(0) == T_NAME) bname = expect_name('a block data name')
        nodes(b)%name = bname
        call expect_eos()
        call parse_block(b, stop_at)
        if (failing) return
        call normalize_spec(b, 0)
        if (stop_at /= S_END_BLOCK_DATA .and. stop_at /= S_END) then
            call error_here('expected END BLOCK DATA')
            return
        end if
        if (is_word(0, 'endblockdata')) then
            p = p + 1
        else if (is_word(1, 'blockdata')) then
            p = p + 2
        else if (is_word(1, 'block')) then
            p = p + 3
        else
            p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= bname) call error_here('END BLOCK DATA name "' // tx(0) // '" does not match "' // bname // '"')
            p = p + 1
        end if
        call expect_eos()
    end function

    ! [prefixes] FUNCTION name ([dummies]) [RESULT (r)] [BIND (C ...)], body,
    ! END [FUNCTION [name]]; likewise SUBROUTINE. Prefixes: a type, PURE,
    ! IMPURE, ELEMENTAL, RECURSIVE, NON_RECURSIVE, MODULE, SIMPLE.
    recursive integer function parse_function() result(f)
        !private
        integer :: flags, base, kexpr, args, d, r, stop_at, line, col, ka, la, lf, d0, r0, tnode, bnd
        character(:), allocatable :: fname, what, tname
        logical :: is_sub, impure, is_class

        f = 0
        d0 = nfmt_defs
        r0 = nfmt_refs
        line = cur_line()
        col = cur_col()
        flags = 0
        base = 0
        kexpr = 0
        is_sub = .false.
        impure = .false.
        do
            if (failing) return
            if (tk(0) /= T_NAME) then
                call error_here('expected FUNCTION or SUBROUTINE' // found())
                return
            end if
            select case (tx(0))
            case ('pure')
                flags = ior(flags, FN_PURE)
                p = p + 1
            case ('elemental')
                flags = ior(flags, FN_ELEMENTAL)
                p = p + 1
            case ('impure')
                impure = .true.
                flags = ior(flags, FN_IMPURE)
                p = p + 1
            case ('recursive')
                flags = ior(flags, FN_RECURSIVE)
                p = p + 1
            case ('non_recursive')
                flags = ior(flags, FN_NON_RECURSIVE)
                p = p + 1
            case ('module')
                flags = ior(flags, FN_MODULE)
                p = p + 1
            case ('simple')
                flags = ior(flags, FN_SIMPLE)
                p = p + 1
            case ('subroutine')
                is_sub = .true.
                p = p + 1
                exit
            case ('function')
                p = p + 1
                exit
            case ('integer', 'real', 'logical', 'double', 'doubleprecision', 'complex', 'doublecomplex', &
                        'character', 'type', 'class')
                if (base /= 0) call error_here('the function type is given twice')
                call parse_type_spec(base, tname, ka, la, lf, is_class)
                if (base == BASE_CHARACTER .or. base == BASE_DERIVED) then
                    ! The type is held in a node: name = derived type, a = kind
                    ! (type parameters for a derived type), b = CHARACTER
                    ! length, ival = length flags, op = 1 for CLASS.
                    tnode = new_node(N_NAME, line, col)
                    nodes(tnode)%name = tname
                    nodes(tnode)%a = ka
                    nodes(tnode)%b = la
                    nodes(tnode)%ival = lf
                    if (is_class) nodes(tnode)%op = 1
                    kexpr = tnode
                else
                    kexpr = ka
                end if
            case default
                call error_here('expected FUNCTION or SUBROUTINE' // found())
                return
            end select
        end do
        if (is_sub) then
            what = 'SUBROUTINE'
            if (base /= 0) call fail(line, col, 'a subroutine has no type', EXIT_SOURCE_ERROR)
            if (impure .and. iand(flags, FN_PURE) /= 0) &
                    call fail(line, col, 'a subroutine cannot be both PURE and IMPURE', EXIT_SOURCE_ERROR)
        else
            what = 'FUNCTION'
            if (impure .and. iand(flags, FN_PURE) /= 0) &
                    call fail(line, col, 'a function cannot be both PURE and IMPURE', EXIT_SOURCE_ERROR)
        end if
        f = new_node(N_FUNCTION, line, col)
        if (is_sub) nodes(f)%op = PROC_SUBROUTINE
        fname = expect_name('a ' // trim(merge('subroutine', 'function  ', is_sub)) // ' name')
        nodes(f)%name = fname
        nodes(f)%ival = flags
        nodes(f)%c = base
        nodes(f)%d = kexpr
        args = new_node(N_ARGLIST, cur_line(), cur_col())
        nodes(f)%a = args
        if (is_op(0, '(')) then
            p = p + 1
            if (.not. is_op(0, ')')) then
                do
                    if (failing) return
                    d = new_node(N_NAME, cur_line(), cur_col())
                    if (is_op(0, '*')) then
                        ! An alternate return.
                        nodes(d)%name = '*'
                        p = p + 1
                    else
                        nodes(d)%name = expect_name('a dummy argument name')
                    end if
                    call add_kid(args, d)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
            end if
            call expect_op(')')
        else if (.not. is_sub) then
            call error_here('expected "(" after the function name' // found())
        end if
        ! RESULT (r) and BIND (C ...), in either order.
        do
            if (failing) return
            if (is_word(0, 'result') .and. is_op(1, '(')) then
                if (is_sub) call error_here('a subroutine has no RESULT')
                if (nodes(f)%b /= 0) call error_here('RESULT is given twice')
                p = p + 2
                r = new_node(N_NAME, cur_line(), cur_col())
                nodes(r)%name = expect_name('a result name')
                nodes(f)%b = r
                call expect_op(')')
            else if (is_word(0, 'bind') .and. is_op(1, '(')) then
                if (nodes(f)%e /= 0) call error_here('BIND is given twice')
                bnd = parse_bind_spec()
                nodes(f)%e = bnd
            else
                exit
            end if
        end do
        call expect_eos()
        call parse_block(f, stop_at)
        if (failing) return
        call normalize_spec(f, args)
        select case (stop_at)
        case (S_END)
        case (S_END_FUNCTION)
            if (is_sub) call error_here('expected END SUBROUTINE')
        case (S_END_SUBROUTINE)
            if (.not. is_sub) call error_here('expected END FUNCTION')
        case (S_CONTAINS)
            if (internal_depth > 0) &
                    call error_here('an internal procedure cannot contain procedures of its own')
            call parse_internals(f)
            if (failing) return
            stop_at = block_end()
            if (stop_at == S_END_FUNCTION .and. is_sub) call error_here('expected END SUBROUTINE')
            if (stop_at == S_END_SUBROUTINE .and. .not. is_sub) call error_here('expected END FUNCTION')
            if (stop_at /= S_END .and. stop_at /= S_END_FUNCTION .and. stop_at /= S_END_SUBROUTINE) &
                    call error_here('expected END ' // what)
        case (S_END_PROGRAM, S_END_MODULE, S_END_SUBMODULE, S_END_PROCEDURE)
            call error_here('expected END ' // what)
        case default
            call stray_end(stop_at)
        end select
        if (failing) return
        if (is_word(0, 'endfunction') .or. is_word(0, 'endsubroutine')) then
            p = p + 1
        else
            p = p + 1
            if (is_word(0, 'function') .or. is_word(0, 'subroutine')) p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= fname) call error_here('END ' // what // ' name "' // tx(0) // '" does not match "' // fname // '"')
            p = p + 1
        end if
        call expect_eos()
        call resolve_formats(d0, r0)
    end function

    ! ---------------------------------------------------------------- tokens
    integer function tk(offset)
        integer, intent(in) :: offset

        tk = tl%kind(min(p + offset, tl%n))
    end function

    function tx(offset) result(s)
        integer, intent(in)       :: offset
        character(:), allocatable :: s

        s = tl%str(min(p + offset, tl%n))
    end function

    logical function is_op(offset, text)
        integer, intent(in)      :: offset
        character(*), intent(in) :: text

        is_op = tk(offset) == T_OP
        if (is_op) is_op = tx(offset) == text
    end function

    logical function is_word(offset, text)
        integer, intent(in)      :: offset
        character(*), intent(in) :: text

        is_word = tk(offset) == T_NAME
        if (is_word) is_word = tx(offset) == text
    end function

    integer function cur_line()
        cur_line = tl%line(min(p, tl%n))
    end function

    integer function cur_col()
        cur_col = tl%col(min(p, tl%n))
    end function

    subroutine error_here(msg)
        character(*), intent(in) :: msg

        call fail(cur_line(), cur_col(), msg, EXIT_SOURCE_ERROR)
    end subroutine

    ! Report an error. Unless metafor_base is in recover mode this ends the
    ! process; otherwise the error is recorded and the parse goes to the end
    ! of the file, every loop leaving when failing is set.
    subroutine fail(line, col, msg, code)
        integer, intent(in)      :: line, col, code
        character(*), intent(in) :: msg

        call die(line, col, msg, code)
        p = tl%n + 4
    end subroutine

    subroutine expect_op(text)
        character(*), intent(in) :: text

        if (.not. is_op(0, text)) call error_here('expected "' // text // '"' // found())
        p = p + 1
    end subroutine

    function expect_name(what) result(s)
        character(*), intent(in)  :: what
        character(:), allocatable :: s

        if (tk(0) /= T_NAME) call error_here('expected ' // what // found())
        s = tx(0)
        p = p + 1
    end function

    subroutine expect_eos()
        if (tk(0) /= T_EOS) call error_here('unexpected text at end of statement' // found())
        p = p + 1
    end subroutine

    function found() result(s)
        character(:), allocatable :: s

        select case (tk(0))
        case (T_EOS); s = ', found end of statement'
        case (T_EOF); s = ', found end of file'
        case (T_STR); s = ', found a character literal'
        case default; s = ', found "' // tx(0) // '"'
        end select
    end function

    subroutine skip_eos()
        do while (tk(0) == T_EOS)
            p = p + 1
        end do
    end subroutine

    ! ---------------------------------------------------------------- program
    integer function parse_program() result(root)
        !private
        character(:), allocatable :: pname, ename
        integer :: stop_at, d0, r0

        d0 = nfmt_defs
        r0 = nfmt_refs
        call skip_eos()
        root = new_node(N_PROGRAM, cur_line(), cur_col())
        pname = ''
        if (is_word(0, 'program') .and. tk(1) == T_NAME) then
            p = p + 1
            pname = expect_name('a program name')
            call expect_eos()
        end if
        nodes(root)%name = pname
        call parse_block(root, stop_at)
        if (failing) return
        call normalize_spec(root, 0)
        if (stop_at == S_CONTAINS) then
            call parse_internals(root)
            if (failing) return
            stop_at = block_end()
            if (stop_at /= S_END_PROGRAM .and. stop_at /= S_END) call error_here('expected END PROGRAM')
        end if
        if (stop_at /= S_END_PROGRAM .and. stop_at /= S_END) call stray_end(stop_at)
        ! END [PROGRAM [name]]
        if (is_word(0, 'endprogram')) then
            p = p + 1
        else
            p = p + 1
            if (is_word(0, 'program')) p = p + 1
        end if
        if (tk(0) == T_NAME) then
            ename = tx(0)
            if (ename /= pname) call error_here('END PROGRAM name "' // ename // '" does not match "' // pname // '"')
            p = p + 1
        end if
        call expect_eos()
        call resolve_formats(d0, r0)
    end function

    ! After CONTAINS in a program or procedure: its internal procedures, up to
    ! the END of the host, as an N_CONTAINS kid of the host.
    recursive subroutine parse_internals(host)
        integer, intent(in) :: host
        !private
        integer :: c, f, b

        c = new_node(N_CONTAINS, cur_line(), cur_col())
        p = p + 1
        call expect_eos()
        internal_depth = internal_depth + 1
        do
            if (failing) exit
            call skip_eos()
            if (failing) exit
            if (tk(0) == T_EOF) then
                call error_here('unexpected end of file after CONTAINS')
                exit
            end if
            b = block_end()
            if (b == S_END .or. b == S_END_PROGRAM .or. b == S_END_FUNCTION .or. b == S_END_SUBROUTINE .or. &
                    b == S_END_MODULE .or. b == S_END_SUBMODULE .or. b == S_END_PROCEDURE) exit
            if (is_word(0, 'module')) call error_here('a module cannot be inside a program or procedure')
            if (is_word(0, 'include') .and. tk(1) == T_STR) then
                f = parse_statement()
            else
                f = parse_function()
            end if
            call add_kid(c, f)
        end do
        internal_depth = internal_depth - 1
        call add_kid(host, c)
    end subroutine

    integer function block_end()
        block_end = S_NONE
        if (tk(0) /= T_NAME .or. is_op(1, '=')) return
        select case (tx(0))
        case ('end')
            if (is_word(1, 'do')) then
                block_end = S_END_DO
            else if (is_word(1, 'if')) then
                block_end = S_END_IF
            else if (is_word(1, 'program')) then
                block_end = S_END_PROGRAM
            else if (tk(1) == T_EOS) then
                block_end = S_END
            else if (is_word(1, 'function')) then
                block_end = S_END_FUNCTION
            else if (is_word(1, 'subroutine')) then
                block_end = S_END_SUBROUTINE
            else if (is_word(1, 'module')) then
                block_end = S_END_MODULE
            else if (is_word(1, 'submodule')) then
                block_end = S_END_SUBMODULE
            else if (is_word(1, 'procedure')) then
                block_end = S_END_PROCEDURE
            else if (is_word(1, 'enum') .or. is_word(1, 'enumeration')) then
                block_end = S_END_ENUM
            else if (is_word(1, 'blockdata') .or. (is_word(1, 'block') .and. is_word(2, 'data'))) then
                block_end = S_END_BLOCK_DATA
            else if (is_word(1, 'select')) then
                block_end = S_END_SELECT
            else if (is_word(1, 'type')) then
                block_end = S_END_TYPE
            else if (is_word(1, 'where')) then
                block_end = S_END_WHERE
            else if (is_word(1, 'interface')) then
                block_end = S_END_INTERFACE
            else if (is_word(1, 'block')) then
                block_end = S_END_BLOCK
            else if (is_word(1, 'associate')) then
                block_end = S_END_ASSOCIATE
            else if (is_word(1, 'forall')) then
                block_end = S_END_FORALL
            else if (is_word(1, 'critical')) then
                block_end = S_END_CRITICAL
            else if (spec_only) then
                block_end = S_END_OTHER
            else
                call error_here('END ' // tx(1) // ' is not supported yet')
            end if
        case ('endprogram'); block_end = S_END_PROGRAM
        case ('endfunction'); block_end = S_END_FUNCTION
        case ('endsubroutine'); block_end = S_END_SUBROUTINE
        case ('endselect'); block_end = S_END_SELECT
        case ('endtype'); block_end = S_END_TYPE
        case ('endwhere'); block_end = S_END_WHERE
        case ('endinterface'); block_end = S_END_INTERFACE
        case ('endblock'); block_end = S_END_BLOCK
        case ('endassociate'); block_end = S_END_ASSOCIATE
        case ('endforall'); block_end = S_END_FORALL
        case ('endcritical'); block_end = S_END_CRITICAL
        case ('elsewhere'); block_end = S_ELSEWHERE
        case ('case')
            if (is_op(1, '(') .or. is_word(1, 'default')) block_end = S_CASE
        case ('type')
            if (is_word(1, 'is') .and. is_op(2, '(')) block_end = S_GUARD
        case ('class')
            if ((is_word(1, 'is') .and. is_op(2, '(')) .or. (is_word(1, 'default') .and. tk(2) /= T_NAME)) &
                    block_end = S_GUARD
        case ('typeis', 'classis')
            if (is_op(1, '(')) block_end = S_GUARD
        case ('classdefault')
            block_end = S_GUARD
        case ('rank')
            if (rank_guard_here()) then
                block_end = S_RANK
            else if (is_word(1, 'default') .and. (tk(2) == T_EOS .or. (tk(2) == T_NAME .and. tk(3) == T_EOS))) then
                block_end = S_RANK
            end if
        case ('rankdefault')
            if (tk(1) == T_EOS .or. (tk(1) == T_NAME .and. tk(2) == T_EOS)) block_end = S_RANK
        case ('endmodule'); block_end = S_END_MODULE
        case ('endsubmodule'); block_end = S_END_SUBMODULE
        case ('endprocedure'); block_end = S_END_PROCEDURE
        case ('endenum', 'endenumeration'); block_end = S_END_ENUM
        case ('endblockdata'); block_end = S_END_BLOCK_DATA
        case ('contains'); if (tk(1) == T_EOS) block_end = S_CONTAINS
        case ('enddo'); block_end = S_END_DO
        case ('endif'); block_end = S_END_IF
        case ('elseif'); block_end = S_ELSE_IF
        case ('else')
            if (is_word(1, 'where')) then
                block_end = S_ELSEWHERE
            else if (is_word(1, 'if')) then
                block_end = S_ELSE_IF
            else
                block_end = S_ELSE
            end if
        end select
    end function

    ! A block ended with a statement that closes something other than the
    ! construct being parsed. Report a stray END/ELSE as such; otherwise report
    ! the construct (at line, col) that is missing its END.
    subroutine stray_end(stop_at, construct, line, col)
        integer, intent(in)                :: stop_at
        character(*), intent(in), optional :: construct
        integer, intent(in), optional      :: line, col

        select case (stop_at)
        case (S_END_DO); call error_here('END DO without a matching DO')
        case (S_END_IF); call error_here('END IF without a matching IF')
        case (S_ELSE); call error_here('ELSE without a matching IF')
        case (S_ELSE_IF); call error_here('ELSE IF without a matching IF')
        end select
        if (present(construct)) then
            call fail(line, col, 'this ' // construct // ' has no matching END ' // construct, EXIT_SOURCE_ERROR)
        end if
        select case (stop_at)
        case (S_END_FUNCTION); call error_here('END FUNCTION without a matching FUNCTION')
        case (S_END_SUBROUTINE); call error_here('END SUBROUTINE without a matching SUBROUTINE')
        case (S_CASE); call error_here('CASE without a matching SELECT CASE')
        case (S_END_SELECT); call error_here('END SELECT without a matching SELECT CASE')
        case (S_END_TYPE); call error_here('END TYPE without a matching TYPE')
        case (S_ELSEWHERE); call error_here('ELSEWHERE without a matching WHERE')
        case (S_END_WHERE); call error_here('END WHERE without a matching WHERE')
        case (S_END_INTERFACE); call error_here('END INTERFACE without a matching INTERFACE')
        case (S_END_BLOCK); call error_here('END BLOCK without a matching BLOCK')
        case (S_END_ASSOCIATE); call error_here('END ASSOCIATE without a matching ASSOCIATE')
        case (S_END_CRITICAL); call error_here('END CRITICAL without a matching CRITICAL')
        case (S_END_MODULE); call error_here('END MODULE without a matching MODULE')
        case (S_CONTAINS)
            call error_here('CONTAINS without a matching program or procedure')
        end select
        call error_here('unexpected END')
    end subroutine

    ! Parse statements into parent until a block-ending statement; report which.
    recursive subroutine parse_block(parent, stop_at)
        integer, intent(in)  :: parent
        integer, intent(out) :: stop_at
        !private
        integer :: s, lbl

        do
            if (failing) exit
            stop_at = S_NONE
            if (failing) return
            call skip_eos()
            if (tk(0) == T_EOF) then
                call error_here('unexpected end of file')
                return
            end if
            lbl = read_label()
            stop_at = block_end()
            if (stop_at /= S_NONE) then
                block_end_label = 0
                select case (stop_at)
                case (S_END_DO, S_END, S_END_PROGRAM, S_END_FUNCTION, S_END_SUBROUTINE, S_END_PROCEDURE)
                    ! Branching to END DO continues the loop; to END, ends the unit.
                    if (lbl /= 0) call add_stmt(parent, 0, lbl)
                case (S_END_IF, S_END_SELECT)
                    block_end_label = lbl
                case (S_END_MODULE, S_END_SUBMODULE, S_CONTAINS, S_END_TYPE, S_END_INTERFACE, S_END_ENUM, &
                            S_END_BLOCK_DATA)
                    ! Any statement may have a label (F2018 6.2.5); nothing can
                    ! branch to these.
                    continue
                case default
                    if (lbl /= 0) call error_here('a label on this statement is not supported')
                end select
                return
            end if
            if (lbl /= 0 .and. is_word(0, 'format') .and. (is_op(1, '(') .or. tk(1) == T_STR)) then
                call parse_format_stmt(lbl)
                cycle
            end if
            if (spec_only) then
                select case (nodes(parent)%kind)
                case (N_FUNCTION, N_PROGRAM)
                    if (.not. is_spec_statement()) then
                        call skip_executable(parent)
                        cycle
                    end if
                end select
            end if
            s = parse_statement()
            call add_stmt(parent, s, lbl)
        end do
    end subroutine

    ! Whether the statement here (after any label) is a specification
    ! statement, as opposed to an executable one.
    logical function is_spec_statement() result(yes)
        !private
        integer :: j

        yes = .false.
        if (tk(0) /= T_NAME) return
        if (is_op(1, '=') .or. is_op(1, '=>')) return
        if (is_op(1, ':') .and. tk(2) == T_NAME) return     ! a construct name
        if (is_op(1, '(') .or. is_op(1, '%')) then
            ! name(...) = ... is an assignment, whatever the name.
            j = 1
            do
                if (failing) exit
                if (is_op(j, '(')) then
                    j = after_parens(j)
                else if (is_op(j, '%') .and. tk(j + 1) == T_NAME) then
                    j = j + 2
                else
                    exit
                end if
            end do
            if (is_op(j, '=') .or. is_op(j, '=>')) return
        end if
        select case (tx(0))
        case ('use', 'import', 'implicit', 'integer', 'real', 'logical', 'double', 'doubleprecision', &
                    'doublecomplex', 'character', 'complex', 'dimension', 'allocatable', 'parameter', 'save', &
                    'intrinsic', 'target', 'optional', 'intent', 'external', 'pointer', 'protected', 'value', &
                    'volatile', 'asynchronous', 'contiguous', 'bind', 'codimension', 'data', 'interface', &
                    'namelist', 'common', 'equivalence', 'include', 'enum', 'enumeration', 'generic', 'format', &
                    'private', 'public', 'procedure')
            yes = .true.
        case ('typeof', 'classof')
            yes = is_op(1, '(')
        case ('abstract')
            yes = is_word(1, 'interface')
        case ('type')
            yes = .not. (is_word(1, 'is') .and. is_op(2, '('))
        case ('class')
            yes = is_op(1, '(')
        end select
    end function

    ! Specification-only parsing: skip the executable statements of the unit
    ! parent, up to (not including) its CONTAINS or END statement. Derived type
    ! definitions and interface blocks inside BLOCK constructs are skipped
    ! whole, so their END statements do not end the unit.
    subroutine skip_executable(parent)
        integer, intent(in) :: parent
        !private
        integer :: sk, j, depth

        sk = new_node(N_SKIPPED, cur_line(), cur_col())
        call add_kid(parent, sk)
        call next_statement()
        do
            if (failing) return
            call skip_eos()
            if (tk(0) == T_EOF) return
            j = head_offset()
            if (ends_unit(j)) return
            if (starts_type_def(j)) then
                call skip_through('type')
            else if (starts_interface(j)) then
                depth = 0
                do
                    if (failing) exit
                    call skip_eos()
                    if (tk(0) == T_EOF) return
                    j = head_offset()
                    if (starts_interface(j)) depth = depth + 1
                    if (ends_construct(j, 'interface')) depth = depth - 1
                    call next_statement()
                    if (depth == 0) exit
                end do
            else
                call next_statement()
            end if
        end do
    contains
        ! The offset of a statement's first keyword, after a label and a
        ! construct name.
        integer function head_offset() result(k)
            k = 0
            if (tk(k) == T_INT) k = k + 1
            if (tk(k) == T_NAME .and. is_op(k + 1, ':') .and. tk(k + 2) == T_NAME) k = k + 2
        end function

        logical function ends_unit(k)
            integer, intent(in) :: k

            ends_unit = .false.
            if (tk(k) /= T_NAME .or. is_op(k + 1, '=')) return
            select case (tx(k))
            case ('contains')
                ends_unit = tk(k + 1) == T_EOS
            case ('end')
                ends_unit = tk(k + 1) == T_EOS .or. is_word(k + 1, 'function') .or. &
                        is_word(k + 1, 'subroutine') .or. is_word(k + 1, 'program') .or. &
                        is_word(k + 1, 'procedure')
            case ('endfunction', 'endsubroutine', 'endprogram', 'endprocedure')
                ends_unit = .true.
            end select
        end function

        logical function starts_type_def(k)
            integer, intent(in) :: k

            starts_type_def = .false.
            if (.not. is_word(k, 'type')) return
            if (is_op(k + 1, '::') .or. is_op(k + 1, ',')) then
                starts_type_def = .true.
            else if (tk(k + 1) == T_NAME .and. .not. is_word(k + 1, 'is')) then
                starts_type_def = tk(k + 2) == T_EOS .or. is_op(k + 2, '(')
            end if
        end function

        logical function starts_interface(k)
            integer, intent(in) :: k

            starts_interface = (is_word(k, 'interface') .and. .not. is_op(k + 1, '=')) .or. &
                    (is_word(k, 'abstract') .and. is_word(k + 1, 'interface'))
        end function

        logical function ends_construct(k, word)
            integer, intent(in)      :: k
            character(*), intent(in) :: word

            ends_construct = (is_word(k, 'end') .and. is_word(k + 1, word)) .or. is_word(k, 'end' // word)
        end function

        ! Skip statements through the END word statement.
        subroutine skip_through(word)
            character(*), intent(in) :: word

            do
                if (failing) exit
                call skip_eos()
                if (tk(0) == T_EOF) return
                if (ends_construct(head_offset(), word)) then
                    call next_statement()
                    return
                end if
                call next_statement()
            end do
        end subroutine
    end subroutine

    ! Move past the end of the current statement.
    subroutine next_statement()
        do while (tk(0) /= T_EOS .and. tk(0) /= T_EOF)
            p = p + 1
        end do
        if (tk(0) == T_EOS) p = p + 1
    end subroutine

    ! A statement label at the start of a statement, or 0.
    integer function read_label() result(lbl)
        !private
        integer :: ios

        lbl = 0
        if (tk(0) /= T_INT) return
        if (tk(1) == T_EOS) call error_here('a statement label must be followed by a statement')
        call text_int(tx(0), lbl, ios)
        if (ios /= 0 .or. lbl < 1 .or. lbl > 99999 .or. len(tx(0)) > 5) &
                call error_here('a statement label must be 1 to 99999, with at most 5 digits')
        p = p + 1
    end function

    ! Add statement s (0 for a CONTINUE) with label lbl to parent; after an IF
    ! or SELECT CASE construct whose END had a label, add a labeled CONTINUE.
    subroutine add_stmt(parent, s, lbl)
        integer, intent(in) :: parent, s, lbl
        !private
        integer :: t, c

        t = s
        if (t == 0 .and. lbl /= 0) t = new_node(N_CONTINUE, cur_line(), cur_col())
        if (t == 0) return
        if (lbl /= 0) nodes(t)%label = lbl
        call add_kid(parent, t)
        if ((nodes(t)%kind == N_IF .or. nodes(t)%kind == N_SELECT) .and. block_end_label /= 0) then
            c = new_node(N_CONTINUE, nodes(t)%line, nodes(t)%col)
            nodes(c)%label = block_end_label
            call add_kid(parent, c)
        end if
        block_end_label = 0
    end subroutine

    ! The body of DO n ..., up to and including the statement labeled n (or
    ! "n END DO"); loops may share that statement.
    recursive subroutine parse_labeled_body(s, target, line, col)
        integer, intent(in) :: s, target, line, col
        !private
        integer :: lbl, st, b

        do
            if (failing) exit
            call skip_eos()
            if (failing) return
            if (tk(0) == T_EOF) then
                call fail(line, col, 'no statement has the label ' // int_text(target) // &
                        ' that ends this DO loop', EXIT_SOURCE_ERROR)
                return
            end if
            lbl = read_label()
            b = block_end()
            if (b /= S_NONE) then
                if (b == S_END_DO .and. lbl == target) then
                    call add_stmt(s, 0, lbl)
                    if (is_word(0, 'enddo')) then
                        p = p + 1
                    else
                        p = p + 2
                    end if
                    call expect_eos()
                    return
                end if
                call fail(line, col, 'no statement has the label ' // int_text(target) // ' that ends this DO loop', &
                        EXIT_SOURCE_ERROR)
            end if
            shared_end = 0
            if (lbl /= 0 .and. is_word(0, 'format') .and. (is_op(1, '(') .or. tk(1) == T_STR)) then
                if (lbl == target) call error_here('a FORMAT statement cannot end a DO loop')
                call parse_format_stmt(lbl)
                cycle
            end if
            st = parse_statement()
            call add_stmt(s, st, lbl)
            if (lbl == target .or. shared_end == target) then
                shared_end = target
                return
            end if
        end do
    end subroutine

    ! FORMAT (...) with label lbl, the current token being FORMAT. Its text is
    ! rebuilt from the tokens: blanks outside strings do not matter in a
    ! format, and the tokens keep the characters of names and numbers.
    subroutine parse_format_stmt(lbl)
        integer, intent(in) :: lbl
        !private
        character(:), allocatable :: text, next_name
        integer :: line, col

        line = cur_line()
        col = cur_col()
        p = p + 1
        if (tk(0) == T_STR) then
            ! The lexer keeps a FORMAT specification as raw text.
            text = tx(0)
            p = p + 1
            call expect_eos()
            call add_format(fmt_defs, nfmt_defs, lbl, 0, text, line, col)
            return
        end if
        if (.not. is_op(0, '(')) call error_here('expected "(" after FORMAT' // found())
        text = ''
        do while (tk(0) /= T_EOS .and. tk(0) /= T_EOF)
            if (tk(0) == T_STR) then
                text = text // quoted(tx(0))
            else
                if (tk(0) == T_INT .and. tk(1) == T_NAME) then
                    next_name = tx(1)
                    if (next_name(1:1) == 'h') call error_here('Hollerith constants (nH...) in a FORMAT are not ' // &
                            'supported; use a quoted string')
                end if
                text = text // tx(0)
            end if
            p = p + 1
        end do
        if (text(len(text):len(text)) /= ')') call fail(line, col, 'a FORMAT statement must end with ")"', &
                EXIT_SOURCE_ERROR)
        call expect_eos()
        call add_format(fmt_defs, nfmt_defs, lbl, 0, text, line, col)
    contains
        function quoted(s) result(q)
            character(*), intent(in)  :: s
            character(:), allocatable :: q
            !private
            integer :: i

            q = "'"
            do i = 1, len(s)
                if (s(i:i) == "'") then
                    q = q // "''"
                else
                    q = q // s(i:i)
                end if
            end do
            q = q // "'"
        end function
    end subroutine

    subroutine add_format(list, n, lbl, node, text, line, col)
        type(format_ref), allocatable, intent(inout) :: list(:)
        integer, intent(inout)                       :: n
        integer, intent(in)                          :: lbl, node
        character(*), intent(in)                     :: text
        integer, intent(in), optional                :: line, col
        !private
        type(format_ref), allocatable :: tmp(:)

        if (.not. allocated(list)) allocate(list(16))
        if (n == size(list)) then
            allocate(tmp(2 * n))
            tmp(1:n) = list(1:n)
            call move_alloc(tmp, list)
        end if
        n = n + 1
        list(n)%label = lbl
        list(n)%node = node
        list(n)%text = text
        if (present(line)) then
            list(n)%line = line
            list(n)%col = col
        else
            list(n)%line = cur_line()
            list(n)%col = cur_col()
        end if
    end subroutine

    ! At the end of a program unit whose FORMAT statements and references
    ! start after d0 and r0: give each reference its format.
    subroutine resolve_formats(d0, r0)
        integer, intent(in) :: d0, r0
        !private
        integer :: i, j, k
        logical :: found

        do i = d0 + 1, nfmt_defs
            do j = d0 + 1, i - 1
                if (fmt_defs(j)%label == fmt_defs(i)%label) &
                        call fail(fmt_defs(i)%line, fmt_defs(i)%col, 'the label ' // int_text(fmt_defs(i)%label) // &
                        ' is on another FORMAT statement too', EXIT_SOURCE_ERROR)
            end do
        end do
        do i = r0 + 1, nfmt_refs
            found = .false.
            do j = d0 + 1, nfmt_defs
                if (fmt_defs(j)%label /= fmt_refs(i)%label) cycle
                k = fmt_refs(i)%node
                nodes(k)%name = fmt_defs(j)%text
                found = .true.
                exit
            end do
            if (.not. found) call fail(fmt_refs(i)%line, fmt_refs(i)%col, 'no FORMAT statement has the label ' // &
                    int_text(fmt_refs(i)%label), EXIT_SOURCE_ERROR)
        end do
        nfmt_defs = d0
        nfmt_refs = r0
    end subroutine

    subroutine text_int(text, v, ios)
        character(*), intent(in) :: text
        integer, intent(out)     :: v, ios

        read(text, *, iostat=ios) v
    end subroutine

    function int_text(v) result(t)
        integer, intent(in)       :: v
        character(:), allocatable :: t
        !private
        character(12) :: buf

        write(buf, '(i0)') v
        t = trim(buf)
    end function

    ! ---------------------------------------------------------------- statements
    recursive integer function parse_statement() result(s)
        !private
        character(:), allocatable :: cname, kw
        integer :: line, col, j

        s = 0
        line = cur_line()
        col = cur_col()
        if (tk(0) == T_INT) call error_here('a statement label is not allowed here')
        cname = ''
        if (tk(0) == T_NAME .and. is_op(1, ':') .and. tk(2) == T_NAME) then
            cname = tx(0)
            p = p + 2
            if (.not. (is_word(0, 'do') .or. is_word(0, 'select') .or. is_word(0, 'selectcase') .or. &
                    is_word(0, 'block') .or. is_word(0, 'associate') .or. is_word(0, 'selecttype') .or. &
                    is_word(0, 'if') .or. is_word(0, 'forall') .or. is_word(0, 'critical'))) &
                    call error_here('a construct name must be on IF, DO, SELECT CASE, SELECT TYPE, BLOCK, ' // &
                    'ASSOCIATE, FORALL or CRITICAL' // found())
        end if
        if (tk(0) /= T_NAME) call error_here('expected a statement' // found())
        if (is_op(1, '=') .or. is_op(1, '=>')) then
            s = parse_assignment()
            return
        end if
        if (is_op(1, '(') .or. is_op(1, '%') .or. is_op(1, '[')) then
            ! name(...) =, name(...)(i:j) =, name%comp(...)%comp = ..., x[i] = ...
            j = 1
            do
                if (failing) exit
                if (is_op(j, '(') .or. is_op(j, '[')) then
                    j = after_parens(j)
                else if (is_op(j, '%') .and. tk(j + 1) == T_NAME) then
                    j = j + 2
                else
                    exit
                end if
            end do
            if (is_op(j, '=') .or. is_op(j, '=>')) then
                s = parse_assignment()
                return
            end if
        end if
        kw = tx(0)
        select case (kw)
        case ('implicit')
            p = p + 1
            if (is_word(0, 'none')) then
                p = p + 1
                s = new_node(N_IMPLICIT_NONE, line, col)
                if (is_op(0, '(')) then
                    ! IMPLICIT NONE ([TYPE] [, EXTERNAL])
                    p = p + 1
                    do while (tk(0) == T_NAME)
                        select case (tx(0))
                        case ('type'); nodes(s)%ival = ior(nodes(s)%ival, int(IMPLICIT_TYPE, i8))
                        case ('external'); nodes(s)%ival = ior(nodes(s)%ival, int(IMPLICIT_EXTERNAL, i8))
                        case default; call error_here('expected TYPE or EXTERNAL' // found())
                        end select
                        p = p + 1
                        if (.not. is_op(0, ',')) exit
                        p = p + 1
                    end do
                    call expect_op(')')
                else
                    nodes(s)%ival = IMPLICIT_TYPE
                end if
            else
                ! An implicit typing rule, as in IMPLICIT REAL (A-H, O-Z): kept, not interpreted.
                s = new_node(N_IMPLICIT, line, col)
                call next_statement()
                p = p - 1
            end if
            call expect_eos()
        case ('integer', 'real', 'logical', 'double', 'doubleprecision', 'character', 'complex', 'doublecomplex')
            s = parse_declaration()
        case ('type')
            if (is_op(1, '(')) then
                s = parse_declaration()
            else
                s = parse_type_def()
            end if
        case ('class')
            if (.not. is_op(1, '(')) call error_here('expected ( after CLASS')
            s = parse_declaration()
        case ('typeof', 'classof')
            ! TYPEOF(x) and CLASSOF(x) (F2023): the declared type of x.
            s = parse_declaration()
        case ('procedure')
            ! PROCEDURE(interface) [, attributes] :: names
            if (.not. is_op(1, '(')) call error_here('expected ( after PROCEDURE')
            s = parse_declaration()
        case ('if')
            s = parse_if(cname)
        case ('do')
            s = parse_do(cname)
        case ('select', 'selectcase', 'selecttype', 'selectrank')
            if (kw == 'selecttype') then
                s = parse_select_type(cname, line, col)
            else if (kw == 'selectrank') then
                s = parse_select_rank(cname, line, col)
            else
                s = parse_select(cname)
            end if
        case ('where')
            s = parse_where()
        case ('exit', 'cycle')
            p = p + 1
            if (kw == 'exit') then
                s = new_node(N_EXIT, line, col)
            else
                s = new_node(N_CYCLE, line, col)
            end if
            if (tk(0) == T_NAME) then
                nodes(s)%name = tx(0)
                p = p + 1
            end if
            call expect_eos()
        case ('print')
            s = parse_print()
        case ('write')
            s = parse_write()
        case ('stop')
            p = p + 1
            s = parse_stop(line, col, .false.)
        case ('error')
            p = p + 1
            if (.not. is_word(0, 'stop')) call error_here('expected STOP after ERROR')
            p = p + 1
            s = parse_stop(line, col, .true.)
        case ('errorstop')
            p = p + 1
            s = parse_stop(line, col, .true.)
        case ('pause')
            ! PAUSE [code] (deleted in F95): an N_STOP with ival = 2.
            p = p + 1
            s = parse_stop(line, col, .false.)
            if (nodes(s)%b /= 0) call error_here('PAUSE has no QUIET=')
            nodes(s)%ival = 2
        case ('critical')
            s = parse_critical(cname)
        case ('sync', 'syncall', 'syncimages', 'syncmemory')
            s = parse_sync()
        case ('lock', 'unlock')
            s = parse_lock()
        case ('event')
            s = parse_event()
        case ('form', 'change', 'syncteam', 'endteam', 'formteam', 'changeteam')
            call error_here('teams (FORM TEAM, CHANGE TEAM) are not supported yet')
        case ('continue')
            p = p + 1
            call expect_eos()
            s = new_node(N_CONTINUE, line, col)
        case ('call')
            s = parse_call()
        case ('use')
            s = parse_use()
        case ('private', 'public')
            p = p + 1
            s = new_node(N_ACCESS, line, col)
            if (kw == 'private') nodes(s)%ival = 1
            if (is_op(0, '::')) then
                p = p + 1
                if (tk(0) == T_EOS) call error_here('expected a list of names after "::"')
            end if
            if (tk(0) /= T_EOS) call parse_name_list(s)
            call expect_eos()
        case ('return')
            p = p + 1
            if (tk(0) /= T_EOS) call error_here('alternate returns are not supported')
            call expect_eos()
            s = new_node(N_RETURN, line, col)
        case ('allocate', 'deallocate')
            p = p + 1
            if (kw == 'allocate') then
                s = new_node(N_ALLOCATE, line, col)
            else
                s = new_node(N_DEALLOCATE, line, col)
            end if
            call expect_op('(')
            nodes(s)%name = ''
            if (kw == 'allocate' .and. allocate_type_spec_here()) then
                block
                    integer :: base, ka, la, lf
                    logical :: is_class
                    character(:), allocatable :: tname
                    ! name = '$' and the type keyword(s), op = base type,
                    ! a = kind, b = CHARACTER length, ival = length flags.
                    nodes(s)%name = '$' // tx(0)
                    if (tx(0) == 'double') nodes(s)%name = '$double' // tx(1)
                    call parse_type_spec(base, tname, ka, la, lf, is_class)
                    if (failing) return
                    nodes(s)%op = base
                    nodes(s)%a = ka
                    nodes(s)%b = la
                    nodes(s)%ival = lf
                end block
                call expect_op('::')
            else if (kw == 'allocate' .and. tk(0) == T_NAME .and. is_op(1, '::')) then
                nodes(s)%name = tx(0)
                p = p + 2
            else if (kw == 'allocate' .and. tk(0) == T_NAME .and. is_op(1, '(')) then
                if (is_op(after_parens(1), '::')) &
                        call error_here('ALLOCATE with a parameterized derived type-spec is not supported yet')
            end if
            call parse_args(s)
            call expect_eos()
        case ('module')
            call error_here('a module cannot be inside a program or procedure')
        case ('function', 'subroutine', 'pure', 'elemental', 'recursive', 'impure')
            call error_here('a procedure in a program must come after CONTAINS')
        case ('read')
            s = parse_read()
        case ('open', 'close', 'inquire', 'rewind', 'backspace', 'endfile', 'flush')
            s = parse_io_control(kw)
        case ('dimension', 'allocatable', 'parameter', 'save', 'intrinsic', 'target', 'optional', 'intent', &
                    'external', 'pointer', 'protected', 'value', 'volatile', 'asynchronous', 'contiguous', &
                    'codimension', 'bind')
            s = parse_attr_stmt(kw)
        case ('data')
            s = parse_data()
        case ('interface')
            s = parse_interface()
        case ('abstract')
            if (.not. is_word(1, 'interface')) call error_here('expected INTERFACE after ABSTRACT')
            p = p + 1
            s = parse_interface()
            nodes(s)%op = 1
        case ('goto', 'go')
            s = parse_goto()
        case ('import')
            s = parse_import()
        case ('nullify')
            p = p + 1
            s = new_node(N_NULLIFY, line, col)
            call expect_op('(')
            call parse_args(s)
            call expect_eos()
        case ('block')
            if (tk(1) /= T_EOS) call error_here('expected the end of the statement after BLOCK')
            s = parse_block_construct(cname)
        case ('associate')
            s = parse_associate(cname)
        case ('assign')
            call error_here('ASSIGN and assigned GO TO are not supported')
        case ('contains')
            call error_here('CONTAINS is not allowed here')
        case ('common', 'namelist')
            s = parse_group(kw)
        case ('equivalence')
            ! Storage association: kept, not interpreted.
            s = new_node(N_EQUIVALENCE, line, col)
            call next_statement()
            p = p - 1
            call expect_eos()
        case ('entry')
            s = parse_entry()
        case ('generic')
            s = parse_generic_stmt()
        case ('forall')
            s = parse_forall(cname)
        case ('format')
            call error_here('a FORMAT statement needs a statement label, as in 10 format (i5)')
        case ('include')
            if (tk(1) /= T_STR) call error_here("an INCLUDE line has the form INCLUDE 'file', alone on its line")
            s = new_node(N_INCLUDE, line, col)
            nodes(s)%name = tx(1)
            p = p + 2
            call expect_eos()
        case ('enum', 'enumeration')
            s = parse_enum()
        case default
            call error_here('unrecognized statement "' // kw // '"')
        end select
    end function

    function upper_kw(s) result(r)
        character(*), intent(in) :: s
        character(len(s))        :: r
        !private
        integer :: i, c

        r = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('a') .and. c <= iachar('z')) r(i:i) = achar(c - 32)
        end do
    end function

    ! A name, or a generic spec OPERATOR(op) or ASSIGNMENT(=), as one name.
    function generic_name() result(nm)
        character(:), allocatable :: nm

        if ((is_word(0, 'read') .or. is_word(0, 'write')) .and. is_op(1, '(') .and. &
                (is_word(2, 'formatted') .or. is_word(2, 'unformatted')) .and. is_op(3, ')')) then
            ! Defined input/output: READ(FORMATTED), WRITE(UNFORMATTED), ...
            nm = tx(0) // '(' // tx(2) // ')'
            p = p + 4
        else if ((is_word(0, 'operator') .or. is_word(0, 'assignment')) .and. is_op(1, '(')) then
            nm = tx(0) // '('
            p = p + 2
            if (tk(0) /= T_OP) call error_here('expected an operator' // found())
            if (nm == 'assignment(' .and. tx(0) /= '=') call error_here('expected = in ASSIGNMENT(=)')
            if (nm == 'operator(' .and. tx(0) == '=') call error_here('use ASSIGNMENT(=) for assignment')
            nm = nm // tx(0) // ')'
            p = p + 1
            call expect_op(')')
        else
            nm = expect_name('a name')
        end if
    end function

    subroutine parse_name_list(s)
        integer, intent(in) :: s
        !private
        integer :: item

        do
            if (failing) exit
            item = new_node(N_NAME, cur_line(), cur_col())
            nodes(item)%name = generic_name()
            call add_kid(s, item)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
    end subroutine

    ! USE [, INTRINSIC] [::] name [, ONLY: list | , rename-list]
    integer function parse_use() result(s)
        !private
        integer :: item, remote

        s = new_node(N_USE, cur_line(), cur_col())
        p = p + 1
        if (is_op(0, ',')) then
            p = p + 1
            if (is_word(0, 'intrinsic')) then
                nodes(s)%op = 1
            else if (.not. is_word(0, 'non_intrinsic')) then
                call error_here('expected INTRINSIC or NON_INTRINSIC' // found())
            end if
            p = p + 1
            call expect_op('::')
        else if (is_op(0, '::')) then
            p = p + 1
        end if
        nodes(s)%name = expect_name('a module name')
        if (is_op(0, ',')) then
            p = p + 1
            if (is_word(0, 'only') .and. is_op(1, ':')) then
                p = p + 2
                nodes(s)%ival = 1
                if (tk(0) == T_EOS) then
                    p = p + 1
                    return
                end if
            end if
            do
                if (failing) exit
                item = new_node(N_NAME, cur_line(), cur_col())
                nodes(item)%name = generic_name()
                if (is_op(0, '=>')) then
                    p = p + 1
                    remote = new_node(N_NAME, cur_line(), cur_col())
                    nodes(remote)%name = generic_name()
                    nodes(item)%a = remote
                else if (nodes(s)%ival == 0) then
                    call error_here('expected "=>" in the rename list of USE')
                end if
                call add_kid(s, item)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
        end if
        call expect_eos()
    end function

    integer function parse_call() result(s)
        !private
        integer :: line, col, d

        line = cur_line()
        col = cur_col()
        p = p + 1
        if (tk(0) /= T_NAME) call error_here('expected a subroutine name after CALL' // found())
        s = new_node(N_CALL_STMT, line, col)
        nodes(s)%name = tx(0)
        if (is_op(1, '%') .or. (is_op(1, '(') .and. is_op(after_parens(1), '%'))) then
            ! CALL obj%binding(args): a type-bound procedure.
            d = parse_primary()
            if (nodes(d)%kind /= N_COMPONENT) call error_here('expected a type-bound procedure after CALL')
            nodes(s)%a = d
            nodes(s)%name = nodes(d)%name
            call expect_eos()
            return
        end if
        p = p + 1
        if (is_op(0, '(')) then
            p = p + 1
            call parse_args(s)
        end if
        call expect_eos()
    end function

    ! Offset from p of the token after the parenthesized list that starts at
    ! offset k.
    integer function after_parens(k) result(j)
        integer, intent(in) :: k
        !private
        integer :: level

        level = 0
        j = k
        do
            if (failing) exit
            if (tk(j) == T_EOS .or. tk(j) == T_EOF) return
            if (is_op(j, '(') .or. is_op(j, '[')) level = level + 1
            if (is_op(j, ')') .or. is_op(j, ']')) then
                level = level - 1
                if (level == 0) then
                    j = j + 1
                    return
                end if
            end if
            j = j + 1
        end do
    end function

    ! Arguments or subscripts after "(", through the closing ")". Each is an
    ! expression, a keyword argument (N_KWARG) or a subscript triplet (N_RANGE).
    recursive subroutine parse_args(parent)
        integer, intent(in) :: parent
        !private
        integer :: arg, val

        if (is_op(0, ')')) then
            p = p + 1
            return
        end if
        do
            if (failing) exit
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                arg = new_node(N_KWARG, cur_line(), cur_col())
                nodes(arg)%name = tx(0)
                p = p + 2
                val = parse_expr()
                nodes(arg)%a = val
            else
                arg = parse_subscript()
            end if
            call add_kid(parent, arg)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    end subroutine

    ! An expression, or a triplet [lo] : [hi] [: stride].
    recursive integer function parse_subscript() result(e)
        !private
        integer :: lo, hi, st, l, c

        l = cur_line(); c = cur_col()
        if (is_op(0, '@')) then
            ! A multiple subscript (F2023): @v, or @lo:hi:stride.
            p = p + 1
            lo = parse_subscript()
            e = new_node(N_MULTI, l, c)
            nodes(e)%a = lo
            return
        end if
        lo = 0
        if (.not. is_op(0, ':') .and. .not. is_op(0, '::')) then
            lo = parse_expr()
            if (.not. is_op(0, ':') .and. .not. is_op(0, '::')) then
                e = lo
                return
            end if
        end if
        hi = 0
        st = 0
        if (is_op(0, '::')) then
            p = p + 1
            st = parse_expr()
        else
            p = p + 1
            ! (lo:* ends a cosubscript list in ALLOCATE: the caller takes the "*".)
            if (.not. (is_op(0, ',') .or. is_op(0, ')') .or. is_op(0, ':') .or. is_op(0, ']') .or. is_op(0, '*'))) &
                    hi = parse_expr()
            if (is_op(0, ':')) then
                p = p + 1
                st = parse_expr()
            end if
        end if
        e = new_node(N_RANGE, l, c)
        nodes(e)%a = lo
        nodes(e)%b = hi
        nodes(e)%c = st
    end function

    ! Array bounds in a declaration: (spec, ...) where spec is hi, lo:hi, ":",
    ! "*", lo:* or lo:; or (..) for an assumed rank.
    integer function parse_shape() result(sh)
        sh = parse_bounds('(', ')')
    end function

    ! Coarray cobounds: [spec, ...], specs as for parse_shape.
    integer function parse_coshape() result(sh)
        sh = parse_bounds('[', ']')
    end function

    integer function parse_bounds(opener, closer) result(sh)
        character(*), intent(in) :: opener, closer
        !private
        integer :: spec, lo, hi, l, c

        sh = new_node(N_SHAPE, cur_line(), cur_col())
        call expect_op(opener)
        do
            if (failing) return
            l = cur_line(); c = cur_col()
            if (is_op(0, '..')) then
                p = p + 1
                spec = new_node(N_RANGE, l, c)
                nodes(spec)%ival = 2
            else if (is_op(0, ':')) then
                p = p + 1
                spec = new_node(N_RANGE, l, c)
            else if (is_op(0, '*')) then
                p = p + 1
                spec = new_node(N_RANGE, l, c)
                nodes(spec)%ival = 1
            else
                lo = parse_expr()
                if (is_op(0, ':')) then
                    p = p + 1
                    if (is_op(0, '*')) then
                        p = p + 1
                        spec = new_node(N_RANGE, l, c)
                        nodes(spec)%a = lo
                        nodes(spec)%ival = 1
                    else if (is_op(0, ',') .or. is_op(0, closer)) then
                        ! Assumed or deferred shape with a lower bound.
                        spec = new_node(N_RANGE, l, c)
                        nodes(spec)%a = lo
                    else
                        hi = parse_expr()
                        spec = new_node(N_RANGE, l, c)
                        nodes(spec)%a = lo
                        nodes(spec)%b = hi
                    end if
                else
                    spec = lo
                end if
            end if
            call add_kid(sh, spec)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(closer)
    end function

    integer function parse_assignment() result(s)
        !private
        integer :: target, value, line, col

        line = cur_line()
        col = cur_col()
        if (is_op(1, '(') .or. is_op(1, '%') .or. is_op(1, '[')) then
            target = parse_primary()
        else
            target = new_node(N_NAME, line, col)
            nodes(target)%name = tx(0)
            p = p + 1
        end if
        if (is_op(0, '=>')) then
            ! Pointer assignment.
            p = p + 1
            ! With bounds, p(lo:) => t or p(1:n) => t, the target is an N_CALL of them.
            value = parse_expr()
            call expect_eos()
            s = new_node(N_PTR_ASSIGN, line, col)
            nodes(s)%a = target
            nodes(s)%b = value
            return
        end if
        call expect_op('=')
        value = parse_expr()
        call expect_eos()
        s = new_node(N_ASSIGN, line, col)
        nodes(s)%a = target
        nodes(s)%b = value
    end function

    ! [name:] CRITICAL [(STAT=, ERRMSG=)] ... END CRITICAL [name]: an N_BLOCK
    ! with ival = 2.
    recursive integer function parse_critical(cname) result(s)
        character(*), intent(in) :: cname
        !private
        integer :: line, col, stop_at, a

        line = cur_line()
        col = cur_col()
        s = new_node(N_BLOCK, line, col)
        nodes(s)%name = cname
        nodes(s)%ival = 2
        p = p + 1
        if (is_op(0, '(')) then
            a = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(s)%a = a
            p = p + 1
            call parse_args(a)
        end if
        call expect_eos()
        call parse_block(s, stop_at)
        if (failing) return
        if (stop_at /= S_END_CRITICAL) then
            if (stop_at == S_END_PROGRAM .or. stop_at == S_END) call stray_end(stop_at, 'CRITICAL', line, col)
            call stray_end(stop_at)
        end if
        call end_construct('CRITICAL', cname)
    end function

    ! SYNC ALL [(...)], SYNC IMAGES (set [, ...]), SYNC MEMORY [(...)].
    integer function parse_sync() result(s)
        !private
        character(:), allocatable :: what
        integer :: k, v

        s = new_node(N_SYNC, cur_line(), cur_col())
        if (tx(0) == 'sync') then
            p = p + 1
            if (tk(0) /= T_NAME) call error_here('expected ALL, IMAGES or MEMORY after SYNC' // found())
            what = tx(0)
        else
            what = tx(0)
            what = what(5:)
        end if
        if (failing) return
        p = p + 1
        select case (what)
        case ('all'); nodes(s)%op = 1
        case ('images'); nodes(s)%op = 2
        case ('memory'); nodes(s)%op = 3
        case ('team'); call error_here('teams (SYNC TEAM) are not supported yet')
        case default; call error_here('expected ALL, IMAGES or MEMORY after SYNC')
        end select
        if (failing) return
        if (nodes(s)%op == 2 .and. .not. is_op(0, '(')) call error_here('SYNC IMAGES needs (image set)')
        if (is_op(0, '(')) then
            p = p + 1
            if (nodes(s)%op == 2) then
                if (is_op(0, '*')) then
                    nodes(s)%ival = 1
                    p = p + 1
                else
                    v = parse_expr()
                    nodes(s)%a = v
                end if
                if (is_op(0, ',')) then
                    p = p + 1
                else
                    call expect_op(')')
                    call expect_eos()
                    return
                end if
            end if
            call parse_args(s)
            do k = 1, nkids(s)
                if (nodes(kid(s, k))%kind /= N_KWARG) then
                    call fail(nodes(kid(s, k))%line, nodes(kid(s, k))%col, 'expected STAT= or ERRMSG=', &
                            EXIT_SOURCE_ERROR)
                    return
                end if
            end do
        end if
        call expect_eos()
    end function

    ! LOCK (lock-variable [, ACQUIRED_LOCK=, STAT=, ERRMSG=]) and UNLOCK.
    integer function parse_lock() result(s)
        s = new_node(N_LOCK, cur_line(), cur_col())
        nodes(s)%op = merge(1, 2, tx(0) == 'lock')
        p = p + 1
        call parse_variable_and_specifiers(s, 'LOCK and UNLOCK need a lock variable')
    end function

    ! EVENT POST (event-variable [, STAT=, ERRMSG=]) and EVENT WAIT (...,
    ! UNTIL_COUNT=).
    integer function parse_event() result(s)
        s = new_node(N_EVENT, cur_line(), cur_col())
        p = p + 1
        if (is_word(0, 'post')) then
            nodes(s)%op = 1
        else if (is_word(0, 'wait')) then
            nodes(s)%op = 2
        else
            call error_here('expected POST or WAIT after EVENT' // found())
            return
        end if
        p = p + 1
        call parse_variable_and_specifiers(s, 'EVENT POST and EVENT WAIT need an event variable')
    end function

    ! (variable [, specifiers]) of LOCK, UNLOCK and EVENT: a = the variable,
    ! kids = the N_KWARG specifiers.
    subroutine parse_variable_and_specifiers(s, missing)
        integer, intent(in)      :: s
        character(*), intent(in) :: missing
        !private
        integer :: list, k

        call expect_op('(')
        if (failing) return
        list = new_node(N_ARGLIST, cur_line(), cur_col())
        call parse_args(list)
        if (failing) return
        if (nkids(list) == 0) then
            call error_here(missing)
            return
        end if
        nodes(s)%a = kid(list, 1)
        do k = 2, nkids(list)
            call add_kid(s, kid(list, k))
        end do
        call expect_eos()
    end subroutine

    ! [name:] BLOCK, specification part, executable statements, END BLOCK [name].
    recursive integer function parse_block_construct(cname) result(s)
        character(*), intent(in) :: cname
        !private
        integer :: line, col, stop_at

        line = cur_line()
        col = cur_col()
        s = new_node(N_BLOCK, line, col)
        nodes(s)%name = cname
        p = p + 1
        call expect_eos()
        call parse_block(s, stop_at)
        if (failing) return
        if (stop_at /= S_END_BLOCK) then
            if (stop_at == S_END_PROGRAM .or. stop_at == S_END) call stray_end(stop_at, 'BLOCK', line, col)
            call stray_end(stop_at)
        end if
        call end_construct('BLOCK', cname)
        call normalize_spec(s, 0)
    end function

    ! [name:] ASSOCIATE (a => selector, ...), statements, END ASSOCIATE [name].
    recursive integer function parse_associate(cname) result(s)
        character(*), intent(in) :: cname
        !private
        integer :: line, col, stop_at, list, k, e

        line = cur_line()
        col = cur_col()
        s = new_node(N_ASSOCIATE, line, col)
        nodes(s)%name = cname
        p = p + 1
        call expect_op('(')
        list = new_node(N_ARGLIST, cur_line(), cur_col())
        nodes(s)%a = list
        do
            if (failing) exit
            k = new_node(N_KWARG, cur_line(), cur_col())
            nodes(k)%name = expect_name('an associate name')
            call expect_op('=>')
            e = parse_expr()
            nodes(k)%a = e
            call add_kid(list, k)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
        call expect_eos()
        call parse_block(s, stop_at)
        if (failing) return
        if (stop_at /= S_END_ASSOCIATE) then
            if (stop_at == S_END_PROGRAM .or. stop_at == S_END) call stray_end(stop_at, 'ASSOCIATE', line, col)
            call stray_end(stop_at)
        end if
        call end_construct('ASSOCIATE', cname)
    end function

    ! END word [name] (or ENDword [name]) closing a construct named cname.
    subroutine end_construct(word, cname)
        character(*), intent(in) :: word, cname

        if (tk(0) == T_NAME .and. tx(0) == 'end') then
            p = p + 2
        else
            p = p + 1
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= cname) call error_here('END ' // word // ' name "' // tx(0) // '" does not match the construct')
            p = p + 1
        else if (cname /= '') then
            call error_here('END ' // word // ' for construct "' // cname // '" requires its name')
        end if
        call expect_eos()
    end subroutine

    ! GO TO label, or GO TO (l1, l2, ...) [,] expr.
    integer function parse_goto() result(s)
        !private
        integer :: e, l

        s = new_node(N_GOTO, cur_line(), cur_col())
        if (is_word(0, 'go')) then
            p = p + 1
            if (.not. is_word(0, 'to')) call error_here('expected TO after GO')
        end if
        p = p + 1
        if (tk(0) == T_INT) then
            nodes(s)%ival = label_value()
        else if (is_op(0, '(')) then
            nodes(s)%op = 1
            p = p + 1
            do
                if (failing) exit
                l = new_node(N_INT, cur_line(), cur_col())
                nodes(l)%ival = label_value()
                call add_kid(s, l)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
            if (is_op(0, ',')) p = p + 1
            e = parse_expr()
            nodes(s)%a = e
        else
            call error_here('assigned GO TO is not supported; expected a label after GO TO' // found())
        end if
        call expect_eos()
    end function

    ! END=, ERR= or EOR= label of a READ or WRITE statement s.
    subroutine add_branch(s)
        integer, intent(in) :: s
        !private
        integer :: k, b

        if (nodes(s)%branches == 0) then
            b = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(s)%branches = b
        end if
        k = new_node(N_KWARG, cur_line(), cur_col())
        nodes(k)%name = tx(0)
        p = p + 2
        nodes(k)%ival = label_value()
        do b = 1, nkids(nodes(s)%branches)
            if (nodes(kid(nodes(s)%branches, b))%name == nodes(k)%name) &
                    call error_here(upper_kw(nodes(k)%name) // '= is given twice')
        end do
        call add_kid(nodes(s)%branches, k)
    end subroutine

    ! A mode specifier of READ or WRITE (DECIMAL=, SIGN=, POS=, ...), at its
    ! keyword: an N_KWARG in the modes of s.
    subroutine add_mode(s)
        integer, intent(in) :: s
        !private
        integer :: k, v

        if (nodes(s)%modes == 0) then
            k = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(s)%modes = k
        end if
        k = new_node(N_KWARG, cur_line(), cur_col())
        nodes(k)%name = tx(0)
        p = p + 2
        v = parse_expr()
        nodes(k)%a = v
        call add_kid(nodes(s)%modes, k)
    end subroutine

    ! A label in a GO TO, arithmetic IF or END=, ERR=, EOR= specifier.
    integer function label_value() result(lbl)
        !private
        integer :: ios

        if (tk(0) /= T_INT) call error_here('expected a statement label' // found())
        call text_int(tx(0), lbl, ios)
        if (ios /= 0 .or. lbl < 1 .or. lbl > 99999) call error_here('a statement label must be 1 to 99999')
        p = p + 1
    end function

    ! INTERFACE, interface bodies (functions and subroutines with only their
    ! specification part), END INTERFACE. Generic interfaces are not supported.
    recursive integer function parse_interface() result(s)
        !private
        integer :: f

        s = new_node(N_INTERFACE, cur_line(), cur_col())
        p = p + 1
        nodes(s)%name = ''
        if (tk(0) /= T_EOS) nodes(s)%name = generic_name()
        call expect_eos()
        do
            if (failing) exit
            call skip_eos()
            if (failing) return
            if (tk(0) == T_EOF) then
                call error_here('unexpected end of file: missing END INTERFACE')
                return
            end if
            f = read_label()
            if (block_end() == S_END_INTERFACE) exit
            if ((is_word(0, 'module') .and. is_word(1, 'procedure')) .or. is_word(0, 'procedure')) then
                if (nodes(s)%name == '') call error_here('MODULE PROCEDURE needs a generic interface, ' // &
                        'as in INTERFACE name')
                if (is_word(0, 'module')) p = p + 1
                p = p + 1
                if (is_op(0, '::')) p = p + 1
                call parse_name_list(s)
                call expect_eos()
                cycle
            end if
            if (is_word(0, 'include') .and. tk(1) == T_STR) then
                f = parse_statement()
                call add_kid(s, f)
                cycle
            end if
            if (.not. starts_procedure()) call error_here('expected a FUNCTION or SUBROUTINE interface body' // found())
            f = parse_function()
            call add_kid(s, f)
        end do
        if (is_word(0, 'endinterface')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) /= T_EOS) then
            if (generic_name() /= nodes(s)%name) call error_here('END INTERFACE does not name this interface')
        end if
        call expect_eos()
    end function

    ! DATA objects /values/ [[,] objects /values/] ... A value is [r*]c with c
    ! an optionally signed constant (a literal, a named constant or (re, im)).
    integer function parse_data() result(s)
        !private
        integer :: set, objs, vals, e, v, r

        s = new_node(N_DATA, cur_line(), cur_col())
        p = p + 1
        do
            if (failing) exit
            set = new_node(N_DATA_SET, cur_line(), cur_col())
            objs = new_node(N_ARGLIST, cur_line(), cur_col())
            vals = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(set)%a = objs
            nodes(set)%b = vals
            do
                if (failing) exit
                e = parse_primary()
                call add_kid(objs, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op('/')
            do
                if (failing) exit
                if ((tk(0) == T_INT .or. tk(0) == T_NAME) .and. is_op(1, '*')) then
                    v = new_node(N_KWARG, cur_line(), cur_col())
                    r = parse_primary()
                    nodes(v)%a = r
                    p = p + 1
                    r = data_constant()
                    nodes(v)%b = r
                else
                    v = data_constant()
                end if
                call add_kid(vals, v)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op('/')
            call add_kid(s, set)
            if (tk(0) == T_EOS) exit
            if (is_op(0, ',')) p = p + 1
        end do
        call expect_eos()
    contains
        integer function data_constant() result(c)
            !private
            integer :: x

            if (is_op(0, '-') .or. is_op(0, '+')) then
                c = new_node(N_UNARY, cur_line(), cur_col())
                nodes(c)%op = merge(OP_NEG, OP_PLUS, is_op(0, '-'))
                p = p + 1
                x = parse_primary()
                nodes(c)%a = x
            else
                c = parse_primary()
            end if
        end function
    end function

    ! An attribute statement: DIMENSION, CODIMENSION, ALLOCATABLE, PARAMETER,
    ! SAVE, INTRINSIC, EXTERNAL, TARGET, POINTER, OPTIONAL, INTENT, PROTECTED,
    ! VALUE, VOLATILE, ASYNCHRONOUS, CONTIGUOUS or BIND. A COMMON block name
    ! (in SAVE or BIND) becomes an entity named /name/.
    integer function parse_attr_stmt(kw) result(s)
        character(*), intent(in) :: kw
        !private
        integer :: e, v, sh, b

        s = new_node(N_ATTR, cur_line(), cur_col())
        nodes(s)%name = kw
        p = p + 1
        select case (kw)
        case ('parameter')
            call expect_op('(')
            do
                if (failing) return
                e = new_node(N_ENTITY, cur_line(), cur_col())
                nodes(e)%name = expect_name('a constant name')
                call expect_op('=')
                v = parse_expr()
                nodes(e)%a = v
                call add_kid(s, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
            call expect_eos()
            return
        case ('intent')
            call expect_op('(')
            if (is_word(0, 'in') .and. is_word(1, 'out')) then
                nodes(s)%ival = DECL_INTENT_INOUT
                p = p + 1
            else if (is_word(0, 'in')) then
                nodes(s)%ival = DECL_INTENT_IN
            else if (is_word(0, 'out')) then
                nodes(s)%ival = DECL_INTENT_OUT
            else if (is_word(0, 'inout')) then
                nodes(s)%ival = DECL_INTENT_INOUT
            else
                call error_here('expected IN, OUT or INOUT' // found())
            end if
            p = p + 1
            call expect_op(')')
        case ('save')
            if (tk(0) == T_EOS) then
                p = p + 1
                return
            end if
        case ('bind')
            p = p - 1
            b = parse_bind_spec()
            nodes(s)%a = b
        end select
        if (is_op(0, '::')) p = p + 1
        do
            if (failing) return
            e = new_node(N_ENTITY, cur_line(), cur_col())
            if (is_op(0, '/')) then
                p = p + 1
                nodes(e)%name = '/' // expect_name('a COMMON block name') // '/'
                call expect_op('/')
            else
                nodes(e)%name = expect_name('a name')
            end if
            if (is_op(0, '(')) then
                select case (kw)
                case ('dimension', 'allocatable', 'target', 'pointer', 'codimension')
                case default
                    call error_here('a shape is not allowed in a ' // upper_kw(kw) // ' statement')
                end select
                sh = parse_shape()
                nodes(e)%b = sh
            else if (kw == 'dimension') then
                call error_here('DIMENSION needs a shape for "' // nodes(e)%name // '"')
            end if
            if (is_op(0, '[')) then
                sh = parse_coshape()
                nodes(e)%c = sh
            else if (kw == 'codimension') then
                call error_here('CODIMENSION needs cobounds for "' // nodes(e)%name // '"')
            end if
            call add_kid(s, e)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    end function

    ! Merge the attribute statements of the specification part of unit into
    ! its type declarations: each declaration is split into one per entity,
    ! attribute statements set the entity's attributes and move its
    ! declaration to the statement (so that a PARAMETER value or a DIMENSION
    ! may use constants defined before it). A name with no type
    ! declaration gets a BASE_IMPLICIT one. nd dummies (from args) keep SAVE off.
    subroutine normalize_spec(unit, args)
        integer, intent(in) :: unit, args
        !private
        integer, allocatable :: list(:), out(:)
        integer :: n, i, j, k, s, e, d, nl, no, spec_end, m
        logical :: save_all

        n = nkids(unit)
        if (n == 0) return
        spec_end = n + 1
        do i = 1, n
            select case (nodes(kid(unit, i))%kind)
            case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_INTERFACE, &
                        N_IMPORT, N_IMPLICIT, N_ENUM, N_NAMELIST, N_COMMON, N_EQUIVALENCE, N_INCLUDE)
            case default
                spec_end = i
                exit
            end select
        end do
        ! A variable given a value by DATA is implicitly SAVEd: compiler
        ! semantics, left out of specification-only parsing.
        if (.not. spec_only) call data_saves()
        if (.not. any_attr()) return
        allocate(list(4 * n + 4), out(4 * n + 4))
        nl = 0
        do i = 1, spec_end - 1
            s = kid(unit, i)
            if (nodes(s)%kind == N_DECL .and. nkids(s) > 1) then
                do j = 1, nkids(s)
                    d = new_node(N_DECL, nodes(s)%line, nodes(s)%col)
                    nodes(d) = nodes(s)
                    nodes(d)%nk = 0
                    deallocate(nodes(d)%kids)
                    call add_kid(d, kid(s, j))
                    call push(list, nl, d)
                end do
            else
                call push(list, nl, s)
            end if
        end do
        no = 0
        save_all = .false.
        do i = 1, nl
            s = list(i)
            if (nodes(s)%kind /= N_ATTR) then
                call push(out, no, s)
                cycle
            end if
            if (nodes(s)%name == 'save' .and. nkids(s) == 0) then
                save_all = .true.
                cycle
            end if
            if (nodes(s)%name == 'intrinsic') cycle
            if (nodes(s)%name == 'external') then
                ! Marks a declaration as giving the type of an external function.
                do j = 1, nkids(s)
                    k = find_decl(nodes(kid(s, j))%name)
                    if (k == 0) then
                        ! No type: an attribute-only declaration (of a subroutine).
                        k = new_node(N_DECL, nodes(kid(s, j))%line, nodes(kid(s, j))%col)
                        nodes(k)%op = BASE_IMPLICIT
                        m = new_node(N_ENTITY, nodes(kid(s, j))%line, nodes(kid(s, j))%col)
                        nodes(m)%name = nodes(kid(s, j))%name
                        call add_kid(k, m)
                        call push(out, no, k)
                    end if
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_EXTERNAL, i8))
                end do
                cycle
            end if
            ! A statement naming COMMON blocks (SAVE /c/, BIND(C) :: /c/) is kept.
            do j = 1, nkids(s)
                if (nodes(kid(s, j))%name(1:1) == '/') then
                    call push(out, no, s)
                    exit
                end if
            end do
            do j = 1, nkids(s)
                e = kid(s, j)
                if (nodes(e)%name(1:1) == '/') cycle     ! a COMMON block
                k = find_decl(nodes(e)%name)
                if (k == 0) then
                    k = new_node(N_DECL, nodes(e)%line, nodes(e)%col)
                    nodes(k)%op = BASE_IMPLICIT
                    m = new_node(N_ENTITY, nodes(e)%line, nodes(e)%col)
                    nodes(m)%name = nodes(e)%name
                    call add_kid(k, m)
                    call push(out, no, k)
                end if
                d = kid(k, 1)
                select case (nodes(s)%name)
                case ('parameter')
                    if (nodes(d)%a /= 0) call fail(nodes(e)%line, nodes(e)%col, '"' // nodes(e)%name // &
                            '" already has a value', EXIT_SOURCE_ERROR)
                    nodes(d)%a = nodes(e)%a
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_PARAMETER, i8))
                case ('dimension')
                    if (nodes(d)%b /= 0 .or. nodes(k)%b /= 0) call fail(nodes(e)%line, nodes(e)%col, &
                            'the shape of "' // nodes(e)%name // '" is given twice', &
                            EXIT_SOURCE_ERROR)
                    nodes(d)%b = nodes(e)%b
                case ('allocatable')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_ALLOCATABLE, i8))
                    if (nodes(e)%b /= 0) nodes(d)%b = nodes(e)%b
                case ('target')
                    if (nodes(e)%b /= 0) nodes(d)%b = nodes(e)%b
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_TARGET, i8))
                case ('pointer')
                    if (nodes(e)%b /= 0) nodes(d)%b = nodes(e)%b
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_POINTER, i8))
                case ('codimension')
                    continue
                case ('protected')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_PROTECTED, i8))
                case ('value')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_VALUE, i8))
                case ('volatile')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_VOLATILE, i8))
                case ('asynchronous')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_ASYNCHRONOUS, i8))
                case ('contiguous')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_CONTIGUOUS, i8))
                case ('bind')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_BIND_C, i8))
                    nodes(k)%e = nodes(s)%a
                case ('save')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_SAVE, i8))
                case ('optional')
                    nodes(k)%ival = ior(nodes(k)%ival, int(DECL_OPTIONAL, i8))
                case ('intent')
                    if (iand(nodes(k)%ival, int(DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT, i8)) /= 0) &
                            call fail(nodes(e)%line, nodes(e)%col, 'the INTENT of "' // nodes(e)%name // '" is given twice', &
                            EXIT_SOURCE_ERROR)
                    nodes(k)%ival = ior(nodes(k)%ival, nodes(s)%ival)
                end select
                if (nodes(e)%c /= 0) nodes(d)%c = nodes(e)%c     ! cobounds
                ! A declaration seen already moves here, after the constants its
                ! value or shape may use.
                if (in_out(k)) then
                    call remove(out, no, k)
                    call push(out, no, k)
                end if
            end do
        end do
        if (save_all) then
            do i = 1, no
                s = out(i)
                if (nodes(s)%kind /= N_DECL) cycle
                if (iand(nodes(s)%ival, int(DECL_PARAMETER, i8)) /= 0) cycle
                if (is_arg(nodes(kid(s, 1))%name)) cycle
                nodes(s)%ival = ior(nodes(s)%ival, int(DECL_SAVE, i8))
            end do
        end if
        do i = spec_end, n
            call push(out, no, kid(unit, i))
        end do
        nodes(unit)%kids = out(1:no)
        nodes(unit)%nk = no
    contains
        ! A variable given a value by DATA is SAVEd, as by an initializer.
        subroutine data_saves()
            !private
            integer :: q, t, w, x

            ! DATA may also appear among the executable statements.
            do q = 1, n
                t = kid(unit, q)
                if (nodes(t)%kind /= N_DATA) cycle
                do w = 1, nkids(t)
                    do x = 1, nkids(nodes(kid(t, w))%a)
                        call save_object(kid(nodes(kid(t, w))%a, x))
                    end do
                end do
            end do
        end subroutine

        recursive subroutine save_object(o)
            integer, intent(in) :: o
            !private
            integer :: q, t, y

            if (nodes(o)%kind == N_IMPLIED_DO) then
                do q = 1, nkids(o)
                    call save_object(kid(o, q))
                end do
                return
            end if
            do q = 1, spec_end - 1
                t = kid(unit, q)
                if (nodes(t)%kind /= N_DECL) cycle
                do y = 1, nkids(t)
                    if (nodes(kid(t, y))%name == nodes(o)%name) nodes(t)%ival = ior(nodes(t)%ival, int(DECL_SAVE, i8))
                end do
            end do
        end subroutine

        logical function any_attr()
            !private
            integer :: q

            any_attr = .false.
            do q = 1, spec_end - 1
                if (nodes(kid(unit, q))%kind == N_ATTR) any_attr = .true.
            end do
        end function

        subroutine push(a, na, v)
            integer, allocatable, intent(inout) :: a(:)
            integer, intent(inout)              :: na
            integer, intent(in)                 :: v
            !private
            integer, allocatable :: t(:)

            if (na == size(a)) then
                allocate(t(2 * na))
                t(1:na) = a(1:na)
                call move_alloc(t, a)
            end if
            na = na + 1
            a(na) = v
        end subroutine

        subroutine remove(a, na, v)
            integer, intent(inout) :: a(:)
            integer, intent(inout) :: na
            integer, intent(in)    :: v
            !private
            integer :: q

            do q = 1, na
                if (a(q) == v) then
                    a(q:na - 1) = a(q + 1:na)
                    na = na - 1
                    return
                end if
            end do
        end subroutine

        ! The single-entity declaration of name, among those seen or to come.
        integer function find_decl(name) result(dd)
            character(*), intent(in) :: name
            !private
            integer :: q

            do q = 1, no
                dd = out(q)
                if (nodes(dd)%kind == N_DECL) then
                    if (nodes(kid(dd, 1))%name == name) return
                end if
            end do
            do q = i + 1, nl
                dd = list(q)
                if (nodes(dd)%kind == N_DECL) then
                    if (nodes(kid(dd, 1))%name == name) return
                end if
            end do
            dd = 0
        end function

        logical function in_out(dd)
            integer, intent(in) :: dd

            in_out = any(out(1:no) == dd)
        end function

        logical function is_arg(name)
            character(*), intent(in) :: name
            !private
            integer :: q

            is_arg = .false.
            if (args == 0) return
            do q = 1, nkids(args)
                if (nodes(kid(args, q))%name == name) is_arg = .true.
            end do
        end function
    end subroutine

    ! A type declaration statement: type-spec [, attributes] [::] entities.
    ! Also PROCEDURE ([interface]) [, attributes] :: names.
    integer function parse_declaration() result(s)
        !private
        integer :: base, kind_expr, e, init, line, col, attrs, dims, codims, sh, len_expr, len_flags, bnd, &
                pass_arg, x, ka, la, lf
        logical :: has_colons, is_class
        character(:), allocatable :: attr, tname, kw

        s = 0
        line = cur_line()
        col = cur_col()
        kind_expr = 0
        len_expr = 0
        len_flags = 0
        is_class = .false.
        dims = 0
        codims = 0
        bnd = 0
        pass_arg = 0
        if (tx(0) == 'procedure') then
            ! PROCEDURE ([interface | type-spec]): name is the interface.
            base = BASE_PROCEDURE
            p = p + 1
            call expect_op('(')
            tname = ''
            if (is_word(0, 'type') .and. is_op(1, '(') .and. is_intrinsic_type_word(2)) then
                ! PROCEDURE(TYPE(intrinsic-type-spec)) (F2008): as the type.
                kw = tx(2)
                call parse_type_spec(x, tname, kind_expr, la, lf, is_class)
                tname = kw
            else if (is_intrinsic_type_word(0)) then
                kw = tx(0)
                call parse_type_spec(x, tname, kind_expr, la, lf, is_class)
                tname = kw
            else if (.not. is_op(0, ')')) then
                tname = expect_name('an interface name')
            end if
            call expect_op(')')
            is_class = .false.
        else
            call parse_type_spec(base, tname, ka, la, lf, is_class)
            kind_expr = ka
            len_expr = la
            len_flags = lf
        end if
        if (failing) return
        attrs = len_flags
        if (is_class) attrs = ior(attrs, DECL_CLASS)
        do while (is_op(0, ','))
            p = p + 1
            if (failing) return
            attr = expect_name('an attribute')
            select case (attr)
            case ('parameter')
                attrs = ior(attrs, DECL_PARAMETER)
            case ('allocatable')
                attrs = ior(attrs, DECL_ALLOCATABLE)
            case ('dimension')
                if (dims /= 0) call error_here('DIMENSION is given twice')
                dims = parse_shape()
            case ('rank')
                ! RANK(n) (F2023): n deferred or assumed bounds, as DIMENSION(:, ...).
                if (dims /= 0) call error_here('DIMENSION and RANK cannot both be given')
                dims = parse_rank_clause()
            case ('codimension')
                if (codims /= 0) call error_here('CODIMENSION is given twice')
                codims = parse_coshape()
            case ('target')
                attrs = ior(attrs, DECL_TARGET)
            case ('optional')
                attrs = ior(attrs, DECL_OPTIONAL)
            case ('protected')
                attrs = ior(attrs, DECL_PROTECTED)
            case ('save')
                attrs = ior(attrs, DECL_SAVE)
            case ('value')
                attrs = ior(attrs, DECL_VALUE)
            case ('volatile')
                attrs = ior(attrs, DECL_VOLATILE)
            case ('asynchronous')
                attrs = ior(attrs, DECL_ASYNCHRONOUS)
            case ('contiguous')
                attrs = ior(attrs, DECL_CONTIGUOUS)
            case ('intrinsic')
                attrs = ior(attrs, DECL_INTRINSIC)
            case ('kind')
                attrs = ior(attrs, DECL_KIND)
            case ('len')
                attrs = ior(attrs, DECL_LEN)
            case ('intent')
                call expect_op('(')
                if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                        call error_here('INTENT is given twice')
                if (is_word(0, 'in') .and. is_word(1, 'out')) then
                    attrs = ior(attrs, DECL_INTENT_INOUT)
                    p = p + 1
                else if (is_word(0, 'in')) then
                    attrs = ior(attrs, DECL_INTENT_IN)
                else if (is_word(0, 'out')) then
                    attrs = ior(attrs, DECL_INTENT_OUT)
                else if (is_word(0, 'inout')) then
                    attrs = ior(attrs, DECL_INTENT_INOUT)
                else
                    call error_here('expected IN, OUT or INOUT' // found())
                end if
                p = p + 1
                call expect_op(')')
            case ('private')
                if (iand(attrs, DECL_PUBLIC + DECL_PRIVATE) /= 0) call error_here('PUBLIC or PRIVATE is given twice')
                attrs = ior(attrs, DECL_PRIVATE)
            case ('public')
                if (iand(attrs, DECL_PUBLIC + DECL_PRIVATE) /= 0) call error_here('PUBLIC or PRIVATE is given twice')
                attrs = ior(attrs, DECL_PUBLIC)
            case ('pointer')
                attrs = ior(attrs, DECL_POINTER)
            case ('external')
                attrs = ior(attrs, DECL_EXTERNAL)
            case ('nopass')
                if (base /= BASE_PROCEDURE) call error_here('NOPASS is only for procedure pointer components')
                attrs = ior(attrs, DECL_NOPASS)
            case ('pass')
                if (base /= BASE_PROCEDURE) call error_here('PASS is only for procedure pointer components')
                attrs = ior(attrs, DECL_PASS)
                if (is_op(0, '(')) then
                    p = p + 1
                    pass_arg = new_node(N_NAME, cur_line(), cur_col())
                    nodes(pass_arg)%name = expect_name('an argument name')
                    call expect_op(')')
                end if
            case ('bind')
                p = p - 1
                bnd = parse_bind_spec()
                attrs = ior(attrs, DECL_BIND_C)
            case default
                call error_here('unknown attribute ' // upper_kw(attr))
            end select
        end do
        if (failing) return
        has_colons = is_op(0, '::')
        if (has_colons) p = p + 1
        s = new_node(N_DECL, line, col)
        nodes(s)%op = base
        nodes(s)%a = kind_expr
        nodes(s)%b = dims
        nodes(s)%c = len_expr
        nodes(s)%d = codims
        nodes(s)%e = bnd
        nodes(s)%f = pass_arg
        nodes(s)%ival = attrs
        if (base == BASE_DERIVED .or. base == BASE_PROCEDURE) nodes(s)%name = tname
        do
            if (failing) return
            if (tk(0) /= T_NAME) then
                call error_here('expected a variable name' // found())
                return
            end if
            e = new_node(N_ENTITY, cur_line(), cur_col())
            nodes(e)%name = tx(0)
            p = p + 1
            if (is_op(0, '(')) then
                sh = parse_shape()
                nodes(e)%b = sh
            end if
            if (is_op(0, '[')) then
                sh = parse_coshape()
                nodes(e)%c = sh
            end if
            if (is_op(0, '*')) then
                ! A length for this entity: name*n, name*(len), name*(*).
                p = p + 1
                if (is_op(0, '(')) then
                    p = p + 1
                    if (is_op(0, '*')) then
                        nodes(e)%op = DECL_LEN_STAR
                        p = p + 1
                    else if (is_op(0, ':')) then
                        nodes(e)%op = DECL_LEN_COLON
                        p = p + 1
                    else
                        x = parse_expr()
                        nodes(e)%d = x
                    end if
                    call expect_op(')')
                else
                    x = parse_primary()
                    nodes(e)%d = x
                end if
            end if
            if (is_op(0, '=>')) then
                if (.not. has_colons) call error_here('an initializer requires "::" in the declaration')
                if (iand(attrs, DECL_POINTER) == 0 .and. base /= BASE_PROCEDURE) &
                        call error_here('only a POINTER can be initialized with =>')
                p = p + 1
                init = parse_expr()
                nodes(e)%a = init
                nodes(e)%ival = 1
            else if (is_op(0, '=')) then
                if (.not. has_colons) call error_here('an initializer requires "::" in the declaration')
                if (iand(attrs, DECL_POINTER) /= 0) call error_here('a pointer is initialized with "=>"')
                p = p + 1
                init = parse_expr()
                nodes(e)%a = init
            else if (is_op(0, '/') .and. .not. has_colons) then
                ! Old-style initialization, integer n /1/ (a GNU extension).
                if (iand(attrs, DECL_PARAMETER + DECL_POINTER + DECL_ALLOCATABLE) /= 0) &
                        call error_here('old-style initialization is for variables, not PARAMETERs, ' // &
                        'POINTERs or ALLOCATABLEs')
                p = p + 1
                init = old_style_init()
                nodes(e)%a = init
            else if (iand(attrs, DECL_PARAMETER) /= 0) then
                call error_here('PARAMETER "' // nodes(e)%name // '" requires an initializer')
            end if
            call add_kid(s, e)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    end function

    ! Moves the kids of node from to node to, leaving from without kids.
    subroutine move_kids(from, to)
        integer, intent(in) :: from, to
        !private
        integer :: k, c

        do k = 1, nodes(from)%nk
            c = nodes(from)%kids(k)
            call add_kid(to, c)
        end do
        nodes(from)%nk = 0
    end subroutine

    ! Whether the parentheses at the current token hold a substring range
    ! (a ":" at their level), as in a(i)(1:3), rather than the components of a
    ! structure constructor, t(k)(values).
    logical function substring_ahead() result(yes)
        !private
        integer :: j, depth

        yes = .false.
        depth = 0
        j = 0
        do
            if (tk(j) == T_EOS .or. tk(j) == T_EOF) return
            if (is_op(j, '(') .or. is_op(j, '[')) then
                depth = depth + 1
            else if (is_op(j, ')') .or. is_op(j, ']')) then
                depth = depth - 1
                if (depth == 0) return
            else if (depth == 1 .and. (is_op(j, ':') .or. is_op(j, '::'))) then
                yes = .true.
                return
            end if
            j = j + 1
        end do
    end function

    ! An image selector after designator d: d[i, j, STAT=s]; "*" as an N_RANGE
    ! with ival = 1 (in ALLOCATE, a(n)[*]).
    integer function parse_image_selector(d) result(e)
        integer, intent(in) :: d
        !private
        integer :: x, kw, v

        e = new_node(N_COINDEX, cur_line(), cur_col())
        nodes(e)%a = d
        call expect_op('[')
        do
            if (failing) return
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                kw = new_node(N_KWARG, cur_line(), cur_col())
                nodes(kw)%name = tx(0)
                p = p + 2
                v = parse_expr()
                nodes(kw)%a = v
                call add_kid(e, kw)
            else if (is_op(0, '*')) then
                x = new_node(N_RANGE, cur_line(), cur_col())
                nodes(x)%ival = 1
                p = p + 1
                call add_kid(e, x)
            else
                x = parse_subscript()
                if (nodes(x)%kind == N_RANGE .and. is_op(0, '*')) then
                    ! lo:* in ALLOCATE.
                    p = p + 1
                    nodes(x)%ival = 1
                end if
                call add_kid(e, x)
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(']')
    end function

    ! The rest of a conditional expression, after "(" and its first condition
    ! cond: "? e1 [: c2 ? e2] ... : e )".
    recursive integer function parse_conditional(cond, l, c) result(e)
        integer, intent(in) :: cond, l, c
        !private
        integer :: x

        e = new_node(N_COND, l, c)
        call add_kid(e, cond)
        do
            if (failing) return
            call expect_op('?')
            x = parse_expr()
            call add_kid(e, x)
            call expect_op(':')
            x = parse_expr()
            call add_kid(e, x)
            if (.not. is_op(0, '?')) exit
        end do
        call expect_op(')')
    end function

    ! After RANK: (n), as the N_SHAPE of n bounds ":", deferred or assumed.
    ! n is an integer literal or a named constant given an integer literal
    ! earlier in the file (the latest such PARAMETER).
    integer function parse_rank_clause() result(sh)
        !private
        integer :: rexpr, r, k, ios, line, col

        sh = 0
        line = cur_line()
        col = cur_col()
        call expect_op('(')
        if (failing) return
        rexpr = parse_expr()
        call expect_op(')')
        if (failing) return
        r = -1
        select case (nodes(rexpr)%kind)
        case (N_INT)
            call text_int(nodes(rexpr)%name, r, ios)
            if (ios /= 0) r = -1
        case (N_NAME)
            r = parameter_value(nodes(rexpr)%name)
        end select
        if (r < 0 .or. r > 15) then
            call fail(line, col, 'RANK needs an integer literal from 0 to 15, or a named constant given one', &
                    EXIT_SOURCE_ERROR)
            return
        end if
        sh = new_node(N_SHAPE, line, col)
        do k = 1, r
            call add_kid(sh, new_node(N_RANGE, line, col))
        end do
        if (r == 0) sh = 0
    end function

    ! The value of the latest integer PARAMETER name given an integer literal,
    ! or -1.
    integer function parameter_value(name) result(v)
        character(*), intent(in) :: name
        !private
        integer :: d, k, e, ios

        v = -1
        do d = node_count(), 1, -1
            if (nodes(d)%kind /= N_DECL) cycle
            if (iand(nodes(d)%ival, int(DECL_PARAMETER, i8)) == 0) cycle
            do k = 1, nodes(d)%nk
                e = nodes(d)%kids(k)
                if (nodes(e)%name /= name .or. nodes(e)%a == 0) cycle
                if (nodes(nodes(e)%a)%kind /= N_INT) return
                call text_int(nodes(nodes(e)%a)%name, v, ios)
                if (ios /= 0) v = -1
                return
            end do
        end do
    end function

    ! After the first "/" of an old-style initialization: constants, signed,
    ! with repeats r*c as in DATA, then "/". One value without a repeat is the
    ! initializer itself; otherwise an N_ARRAY_CONS of the values, a repeated
    ! one as an N_KWARG (a = the count, b = the value), as in DATA.
    integer function old_style_init() result(init)
        !private
        integer :: v, n, r, line, col

        line = cur_line()
        col = cur_col()
        init = new_node(N_ARRAY_CONS, line, col)
        do
            if (failing) return
            r = 0
            if (tk(0) == T_INT .and. is_op(1, '*')) then
                r = new_node(N_INT, cur_line(), cur_col())
                nodes(r)%name = tx(0)
                p = p + 2
            end if
            v = parse_unary_constant()
            if (r /= 0) then
                n = new_node(N_KWARG, nodes(r)%line, nodes(r)%col)
                nodes(n)%a = r
                nodes(n)%b = v
                v = n
            end if
            call add_kid(init, v)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op('/')
        if (nodes(init)%nk == 1 .and. nodes(nodes(init)%kids(1))%kind /= N_KWARG) init = nodes(init)%kids(1)
    contains
        integer function parse_unary_constant() result(c)
            if (is_op(0, '-') .or. is_op(0, '+')) then
                c = new_node(N_UNARY, cur_line(), cur_col())
                nodes(c)%op = merge(OP_NEG, OP_PLUS, is_op(0, '-'))
                p = p + 1
                nodes(c)%a = parse_primary()
            else
                c = parse_primary()
            end if
        end function
    end function

    ! Whether ALLOCATE's "(" is followed by an intrinsic type-spec and "::".
    logical function allocate_type_spec_here() result(yes)
        yes = .false.
        if (.not. is_intrinsic_type_word(0)) return
        if (is_op(1, '::')) then
            yes = .true.
        else if (is_op(1, '(')) then
            yes = is_op(after_parens(1), '::')
        else if (is_word(1, 'precision') .or. is_word(1, 'complex')) then
            yes = is_op(2, '::')
        end if
    end function

    logical function is_intrinsic_type_word(k)
        integer, intent(in) :: k

        is_intrinsic_type_word = .false.
        if (tk(k) /= T_NAME) return
        select case (tx(k))
        case ('integer', 'real', 'logical', 'complex', 'character', 'double', 'doubleprecision', 'doublecomplex')
            is_intrinsic_type_word = .true.
        end select
    end function

    ! A type specification at the current token: INTEGER [(kind)], REAL*8,
    ! DOUBLE PRECISION, CHARACTER (...), TYPE (t [(type parameters)]),
    ! CLASS (t | *), TYPE (*) or TYPE (intrinsic type). tname is the derived
    ! type ('*' for TYPE(*) and CLASS(*)); kexpr the kind, or for a derived
    ! type an N_ARGLIST of type parameters; lexpr and lflags the CHARACTER length.
    recursive subroutine parse_type_spec(base, tname, kexpr, lexpr, lflags, is_class)
        integer, intent(out)                   :: base, kexpr, lexpr, lflags
        character(:), allocatable, intent(out) :: tname
        logical, intent(out)                   :: is_class

        base = 0
        kexpr = 0
        lexpr = 0
        lflags = 0
        tname = ''
        is_class = .false.
        select case (tx(0))
        case ('integer', 'real', 'logical', 'complex')
            select case (tx(0))
            case ('integer'); base = BASE_INTEGER
            case ('real'); base = BASE_REAL
            case ('logical'); base = BASE_LOGICAL
            case default; base = BASE_COMPLEX
            end select
            p = p + 1
            if (is_op(0, '*')) then
                ! The nonstandard REAL*8 form.
                p = p + 1
                kexpr = parse_primary()
            else if (is_op(0, '(')) then
                p = p + 1
                if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                if (is_word(0, 'len') .and. is_op(1, '=')) call error_here('LEN is only valid for CHARACTER')
                kexpr = parse_expr()
                call expect_op(')')
            end if
        case ('double')
            p = p + 1
            if (is_word(0, 'precision')) then
                base = BASE_DOUBLE
            else if (is_word(0, 'complex')) then
                base = BASE_DCOMPLEX
            else
                call error_here('expected PRECISION or COMPLEX after DOUBLE')
            end if
            p = p + 1
        case ('doubleprecision')
            base = BASE_DOUBLE
            p = p + 1
        case ('doublecomplex')
            base = BASE_DCOMPLEX
            p = p + 1
        case ('character')
            base = BASE_CHARACTER
            p = p + 1
            call parse_char_selector(kexpr, lexpr, lflags)
        case ('type', 'class')
            is_class = tx(0) == 'class'
            base = BASE_DERIVED
            p = p + 1
            call expect_op('(')
            if (is_op(0, '*')) then
                tname = '*'
                p = p + 1
            else if (.not. is_class .and. is_intrinsic_type_word(0)) then
                call parse_type_spec(base, tname, kexpr, lexpr, lflags, is_class)
            else
                tname = expect_name('a type name')
                if (is_op(0, '(')) then
                    p = p + 1
                    kexpr = parse_type_params()
                end if
            end if
            call expect_op(')')
        case ('typeof', 'classof')
            is_class = tx(0) == 'classof'
            p = p + 1
            call expect_op('(')
            call type_of(expect_name('a variable name'))
            call expect_op(')')
        case default
            call error_here('expected a type' // found())
        end select
    contains
        ! TYPEOF(name) (F2023): the type of the latest declaration of name in
        ! the file, its kind and length (the nodes are shared).
        subroutine type_of(name)
            character(*), intent(in) :: name
            !private
            integer :: d, k

            do d = node_count(), 1, -1
                if (nodes(d)%kind /= N_DECL) cycle
                do k = 1, nodes(d)%nk
                    if (nodes(nodes(d)%kids(k))%name /= name) cycle
                    base = nodes(d)%op
                    kexpr = nodes(d)%a
                    lexpr = nodes(d)%c
                    lflags = int(iand(nodes(d)%ival, int(DECL_LEN_STAR + DECL_LEN_COLON, i8)))
                    if (allocated(nodes(d)%name)) tname = nodes(d)%name
                    is_class = is_class .or. iand(nodes(d)%ival, int(DECL_CLASS, i8)) /= 0
                    if (base == BASE_PROCEDURE) call error_here('TYPEOF and CLASSOF take a data object')
                    return
                end do
            end do
            call error_here('TYPEOF and CLASSOF need "' // name // '" declared earlier in the file')
        end subroutine
    end subroutine

    ! After "(" in a derived type specification: the type parameter values
    ! ([name =] value, with ":" as an N_RANGE and "*" as an N_RANGE with
    ! ival = 1), through ")". An N_ARGLIST.
    integer function parse_type_params() result(args)
        !private
        integer :: k, v

        args = new_node(N_ARGLIST, cur_line(), cur_col())
        do
            if (failing) return
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                k = new_node(N_KWARG, cur_line(), cur_col())
                nodes(k)%name = tx(0)
                p = p + 2
                v = param_value()
                nodes(k)%a = v
                call add_kid(args, k)
            else
                v = param_value()
                call add_kid(args, v)
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    contains
        integer function param_value() result(v)
            if (is_op(0, ':')) then
                v = new_node(N_RANGE, cur_line(), cur_col())
                p = p + 1
            else if (is_op(0, '*')) then
                v = new_node(N_RANGE, cur_line(), cur_col())
                nodes(v)%ival = 1
                p = p + 1
            else
                v = parse_expr()
            end if
        end function
    end function

    ! BIND (C [, NAME = expr]) at the current token: an N_BIND.
    integer function parse_bind_spec() result(b)
        !private
        integer :: x

        b = new_node(N_BIND, cur_line(), cur_col())
        p = p + 1
        call expect_op('(')
        if (.not. is_word(0, 'c')) call error_here('expected C in BIND(C)' // found())
        p = p + 1
        if (is_op(0, ',')) then
            p = p + 1
            if (.not. (is_word(0, 'name') .and. is_op(1, '='))) call error_here('expected NAME= in BIND(C)' // found())
            p = p + 2
            x = parse_expr()
            nodes(b)%a = x
        end if
        call expect_op(')')
    end function

    ! IMPORT [[::] names], IMPORT, ONLY: names, IMPORT, NONE, IMPORT, ALL.
    integer function parse_import() result(s)
        s = new_node(N_IMPORT, cur_line(), cur_col())
        p = p + 1
        if (is_op(0, ',')) then
            p = p + 1
            select case (tx(0))
            case ('only')
                nodes(s)%ival = IMPORT_ONLY
                p = p + 1
                call expect_op(':')
            case ('none')
                nodes(s)%ival = IMPORT_NONE
                p = p + 1
            case ('all')
                nodes(s)%ival = IMPORT_ALL
                p = p + 1
            case default
                call error_here('expected ONLY, NONE or ALL after IMPORT,' // found())
            end select
        else if (is_op(0, '::')) then
            p = p + 1
        end if
        if (tk(0) /= T_EOS) call parse_name_list(s)
        call expect_eos()
    end function

    ! ENUM, BIND(C) / ENUMERATOR [::] a [= v], ... / END ENUM, and the F2023
    ! ENUMERATION TYPE [, access] [::] name / ENUMERATOR [::] a, ... /
    ! END ENUMERATION TYPE [name].
    integer function parse_enum() result(s)
        !private
        integer :: e, v, b
        character(:), allocatable :: attr

        s = new_node(N_ENUM, cur_line(), cur_col())
        nodes(s)%name = ''
        if (is_word(0, 'enum')) then
            p = p + 1
            if (is_op(0, ',')) then
                p = p + 1
                b = parse_bind_spec()
                nodes(s)%e = b
            end if
        else
            nodes(s)%op = 1
            p = p + 1
            if (.not. is_word(0, 'type')) call error_here('expected TYPE after ENUMERATION' // found())
            p = p + 1
            do while (is_op(0, ','))
                p = p + 1
                attr = expect_name('an attribute')
                select case (attr)
                case ('public'); nodes(s)%ival = DECL_PUBLIC
                case ('private'); nodes(s)%ival = DECL_PRIVATE
                case default; call error_here('the ' // upper_kw(attr) // ' attribute is not allowed here')
                end select
            end do
            if (is_op(0, '::')) p = p + 1
            nodes(s)%name = expect_name('an enumeration type name')
        end if
        call expect_eos()
        do
            if (failing) exit
            call skip_eos()
            if (failing) return
            if (tk(0) == T_EOF) then
                call error_here('unexpected end of file: missing END ENUM')
                return
            end if
            if (block_end() == S_END_ENUM) exit
            if (.not. is_word(0, 'enumerator')) call error_here('expected ENUMERATOR' // found())
            p = p + 1
            if (is_op(0, '::')) p = p + 1
            do
                if (failing) return
                e = new_node(N_ENTITY, cur_line(), cur_col())
                nodes(e)%name = expect_name('an enumerator name')
                if (is_op(0, '=')) then
                    p = p + 1
                    v = parse_expr()
                    nodes(e)%a = v
                end if
                call add_kid(s, e)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_eos()
        end do
        ! END ENUM | END ENUMERATION TYPE [name]
        if (is_word(0, 'end')) p = p + 1
        p = p + 1
        if (is_word(0, 'type')) p = p + 1
        if (tk(0) == T_NAME) then
            if (tx(0) /= nodes(s)%name) call error_here('END ENUMERATION TYPE name "' // tx(0) // '" does not match')
            p = p + 1
        end if
        call expect_eos()
    end function

    ! GENERIC [, access] :: generic-spec => specific procedures (Fortran 2018).
    integer function parse_generic_stmt() result(s)
        !private
        integer :: nm
        character(:), allocatable :: attr

        s = new_node(N_INTERFACE, cur_line(), cur_col())
        nodes(s)%op = IFACE_GENERIC_STMT
        p = p + 1
        do while (is_op(0, ','))
            p = p + 1
            attr = expect_name('an attribute')
            select case (attr)
            case ('public'); nodes(s)%ival = DECL_PUBLIC
            case ('private'); nodes(s)%ival = DECL_PRIVATE
            case default; call error_here('the ' // upper_kw(attr) // ' attribute is not allowed for GENERIC')
            end select
        end do
        call expect_op('::')
        nodes(s)%name = generic_name()
        call expect_op('=>')
        do
            if (failing) return
            nm = new_node(N_NAME, cur_line(), cur_col())
            nodes(nm)%name = expect_name('a procedure name')
            call add_kid(s, nm)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    end function

    ! NAMELIST /group/ objects [[,] /group/ objects] ... and
    ! COMMON [/[block]/] objects [[,] /[block]/ objects] ...: an N_NAMELIST or
    ! N_COMMON whose kids are N_ARGLIST groups (name = group, '' for blank
    ! COMMON) of N_ENTITY objects (b = N_SHAPE or 0).
    integer function parse_group(kw) result(s)
        character(*), intent(in) :: kw
        !private
        integer :: g, e, sh

        if (kw == 'namelist') then
            s = new_node(N_NAMELIST, cur_line(), cur_col())
        else
            s = new_node(N_COMMON, cur_line(), cur_col())
        end if
        p = p + 1
        g = 0
        do
            if (failing) return
            if (tk(0) == T_EOS) exit
            if (is_op(0, ',') .and. (is_op(1, '/') .or. is_op(1, '//'))) p = p + 1
            if (is_op(0, '//')) then
                ! Blank COMMON: //.
                g = new_node(N_ARGLIST, cur_line(), cur_col())
                nodes(g)%name = ''
                call add_kid(s, g)
                p = p + 1
            else if (is_op(0, '/')) then
                g = new_node(N_ARGLIST, cur_line(), cur_col())
                p = p + 1
                if (is_op(0, '/')) then
                    nodes(g)%name = ''
                else
                    nodes(g)%name = expect_name('a group name')
                end if
                call expect_op('/')
                call add_kid(s, g)
            else if (g == 0) then
                if (kw == 'namelist') call error_here('expected /group/ after NAMELIST' // found())
                g = new_node(N_ARGLIST, cur_line(), cur_col())
                nodes(g)%name = ''
                call add_kid(s, g)
            end if
            do
                if (failing) return
                e = new_node(N_ENTITY, cur_line(), cur_col())
                nodes(e)%name = expect_name('a name')
                if (is_op(0, '(')) then
                    sh = parse_shape()
                    nodes(e)%b = sh
                end if
                call add_kid(g, e)
                if (.not. is_op(0, ',')) exit
                if (is_op(1, '/') .or. is_op(1, '//')) exit
                p = p + 1
            end do
        end do
        call expect_eos()
    end function

    ! ENTRY name [([dummies])] [RESULT (r)] [BIND (C ...)].
    integer function parse_entry() result(s)
        !private
        integer :: args, d, r, b

        s = new_node(N_ENTRY, cur_line(), cur_col())
        p = p + 1
        nodes(s)%name = expect_name('an entry name')
        args = new_node(N_ARGLIST, cur_line(), cur_col())
        nodes(s)%a = args
        if (is_op(0, '(')) then
            p = p + 1
            if (.not. is_op(0, ')')) then
                do
                    if (failing) return
                    d = new_node(N_NAME, cur_line(), cur_col())
                    if (is_op(0, '*')) then
                        nodes(d)%name = '*'
                        p = p + 1
                    else
                        nodes(d)%name = expect_name('a dummy argument name')
                    end if
                    call add_kid(args, d)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
            end if
            call expect_op(')')
        end if
        do
            if (failing) return
            if (is_word(0, 'result') .and. is_op(1, '(')) then
                p = p + 2
                r = new_node(N_NAME, cur_line(), cur_col())
                nodes(r)%name = expect_name('a result name')
                nodes(s)%b = r
                call expect_op(')')
            else if (is_word(0, 'bind') .and. is_op(1, '(')) then
                b = parse_bind_spec()
                nodes(s)%e = b
            else
                exit
            end if
        end do
        call expect_eos()
    end function

    ! After CHARACTER: *n, *(len), (len), (LEN=len), (len, KIND=k),
    ! (KIND=k, LEN=len); len may be * or :.
    recursive subroutine parse_char_selector(kind_expr, len_expr, flags)
        integer, intent(out) :: kind_expr, len_expr, flags
        !private
        integer :: n

        kind_expr = 0
        len_expr = 0
        flags = 0
        if (is_op(0, '*')) then
            p = p + 1
            if (tk(0) == T_INT) then
                len_expr = parse_primary()
            else
                call expect_op('(')
                call length_value()
                call expect_op(')')
            end if
            return
        end if
        if (.not. is_op(0, '(')) return
        p = p + 1
        n = 0
        do
            if (failing) exit
            n = n + 1
            if (is_word(0, 'kind') .and. is_op(1, '=')) then
                p = p + 2
                kind_expr = parse_expr()
            else if (is_word(0, 'len') .and. is_op(1, '=')) then
                p = p + 2
                call length_value()
            else if (n == 1) then
                call length_value()
            else
                kind_expr = parse_expr()
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    contains
        recursive subroutine length_value()
            if (is_op(0, '*')) then
                flags = DECL_LEN_STAR
                p = p + 1
            else if (is_op(0, ':')) then
                flags = DECL_LEN_COLON
                p = p + 1
            else
                len_expr = parse_expr()
            end if
        end subroutine
    end subroutine

    ! [name:] SELECT CASE (expr), then CASE (values) [name] or CASE DEFAULT
    ! [name] blocks, then END SELECT [name].
    ! SELECT TYPE ([name =>] selector), then TYPE IS (t), CLASS IS (t) and
    ! CLASS DEFAULT blocks, then END SELECT.
    recursive integer function parse_select_type(cname, line, col) result(s)
        character(*), intent(in) :: cname
        integer, intent(in)      :: line, col
        !private
        integer :: sel, g, stop_at, an, e, depth

        p = p + 1
        s = new_node(N_SELECT_TYPE, line, col)
        nodes(s)%name = cname
        call expect_op('(')
        if (tk(0) == T_NAME .and. is_op(1, '=>')) then
            an = new_node(N_NAME, cur_line(), cur_col())
            nodes(an)%name = tx(0)
            nodes(s)%c = an
            p = p + 2
        end if
        sel = parse_expr()
        nodes(s)%a = sel
        call expect_op(')')
        call expect_eos()
        call skip_eos()
        stop_at = block_end()
        if (stop_at /= S_GUARD .and. stop_at /= S_END_SELECT) &
                call error_here('only TYPE IS, CLASS IS and CLASS DEFAULT can follow SELECT TYPE')
        do while (stop_at == S_GUARD)
            g = new_node(N_TYPE_GUARD, cur_line(), cur_col())
            select case (tx(0))
            case ('typeis')
                nodes(g)%op = 1
                p = p + 1
            case ('classis')
                nodes(g)%op = 2
                p = p + 1
            case ('classdefault')
                nodes(g)%op = 3
                p = p + 1
            case ('type')
                nodes(g)%op = 1
                p = p + 2
            case default
                if (is_word(1, 'default')) then
                    nodes(g)%op = 3
                else
                    nodes(g)%op = 2
                end if
                p = p + 2
            end select
            nodes(g)%name = ''
            if (nodes(g)%op /= 3) then
                call expect_op('(')
                if (tk(0) /= T_NAME) call error_here('expected a type name' // found())
                select case (tx(0))
                case ('integer', 'real', 'logical', 'character', 'complex', 'double', 'doubleprecision')
                    ! An intrinsic type: name = '$' and the keyword, a = its kind.
                    nodes(g)%name = '$' // tx(0)
                    if (tx(0) == 'double') then
                        p = p + 1
                        if (.not. is_word(0, 'precision')) call error_here('expected PRECISION')
                        nodes(g)%name = '$doubleprecision'
                    end if
                    p = p + 1
                    if (is_op(0, '(')) then
                        p = p + 1
                        if (nodes(g)%name == '$character') then
                            ! character(*), character(len=*, kind=k): the
                            ! selector, skipped (parentheses balanced).
                            depth = 0
                            do while (.not. (is_op(0, ')') .and. depth == 0))
                                if (tk(0) == T_EOS) call error_here('expected )')
                                if (failing) return
                                if (is_op(0, '(')) depth = depth + 1
                                if (is_op(0, ')')) depth = depth - 1
                                p = p + 1
                            end do
                        else
                            if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                            e = parse_expr()
                            nodes(g)%a = e
                        end if
                        call expect_op(')')
                    end if
                case default
                    nodes(g)%name = expect_name('a type name')
                end select
                call expect_op(')')
            end if
            if (tk(0) == T_NAME) then
                if (tx(0) /= cname) call error_here('this construct name does not match SELECT TYPE')
                p = p + 1
            end if
            call expect_eos()
            call add_kid(s, g)
            call parse_block(g, stop_at)
            if (failing) return
            if (stop_at /= S_GUARD .and. stop_at /= S_END_SELECT) call stray_end(stop_at, 'SELECT', line, col)
        end do
        if (is_word(0, 'endselect')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= cname) call error_here('END SELECT name "' // tx(0) // '" does not match the construct')
            p = p + 1
        else if (cname /= '') then
            call error_here('END SELECT for construct "' // cname // '" requires its name')
        end if
        call expect_eos()
    end function

    ! Whether the statement here is a RANK (...) guard of SELECT RANK: the
    ! parenthesized rank, then the end of the statement or a construct name
    ! (not an assignment to an array named rank).
    logical function rank_guard_here() result(yes)
        !private
        integer :: j, depth

        yes = .false.
        if (.not. is_op(1, '(')) return
        depth = 0
        j = 1
        do
            if (tk(j) == T_EOS .or. tk(j) == T_EOF) return
            if (is_op(j, '(')) depth = depth + 1
            if (is_op(j, ')')) depth = depth - 1
            if (depth == 0) exit
            j = j + 1
        end do
        yes = tk(j + 1) == T_EOS .or. (tk(j + 1) == T_NAME .and. tk(j + 2) == T_EOS)
    end function

    ! SELECT RANK ([name =>] selector), then RANK (r), RANK (*) and RANK
    ! DEFAULT blocks, then END SELECT.
    recursive integer function parse_select_rank(cname, line, col) result(s)
        character(*), intent(in) :: cname
        integer, intent(in)      :: line, col
        !private
        integer :: an, g, stop_at

        p = p + 1
        s = new_node(N_SELECT_RANK, line, col)
        nodes(s)%name = cname
        call expect_op('(')
        if (tk(0) == T_NAME .and. is_op(1, '=>')) then
            an = new_node(N_NAME, cur_line(), cur_col())
            nodes(an)%name = tx(0)
            nodes(s)%c = an
            p = p + 2
        end if
        nodes(s)%a = parse_expr()
        call expect_op(')')
        call expect_eos()
        call skip_eos()
        stop_at = block_end()
        if (stop_at /= S_RANK .and. stop_at /= S_END_SELECT) &
                call error_here('only RANK (...) and RANK DEFAULT can follow SELECT RANK')
        do while (stop_at == S_RANK)
            if (failing) return
            g = new_node(N_RANK_CASE, cur_line(), cur_col())
            if (is_word(0, 'rankdefault')) then
                nodes(g)%op = 3
                p = p + 1
            else if (is_word(1, 'default')) then
                nodes(g)%op = 3
                p = p + 2
            else
                p = p + 1
                call expect_op('(')
                if (is_op(0, '*') .and. is_op(1, ')')) then
                    nodes(g)%op = 2
                    p = p + 1
                else
                    nodes(g)%op = 1
                    nodes(g)%a = parse_expr()
                end if
                call expect_op(')')
            end if
            if (tk(0) == T_NAME) then
                if (tx(0) /= cname) call error_here('this construct name does not match SELECT RANK')
                p = p + 1
            end if
            call expect_eos()
            call add_kid(s, g)
            call parse_block(g, stop_at)
            if (failing) return
            if (stop_at /= S_RANK .and. stop_at /= S_END_SELECT) call stray_end(stop_at, 'SELECT', line, col)
        end do
        if (is_word(0, 'endselect')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= cname) call error_here('END SELECT name "' // tx(0) // '" does not match the construct')
            p = p + 1
        else if (cname /= '') then
            call error_here('END SELECT for construct "' // cname // '" requires its name')
        end if
        call expect_eos()
    end function

    recursive integer function parse_select(cname) result(s)
        character(*), intent(in) :: cname
        !private
        integer :: line, col, sel, c, items, item, stop_at

        line = cur_line()
        col = cur_col()
        if (is_word(0, 'select')) then
            p = p + 1
            if (is_word(0, 'type')) then
                s = parse_select_type(cname, line, col)
                return
            end if
            if (is_word(0, 'rank')) then
                s = parse_select_rank(cname, line, col)
                return
            end if
            if (.not. is_word(0, 'case')) call error_here('expected CASE after SELECT' // found())
        end if
        p = p + 1
        call expect_op('(')
        sel = parse_expr()
        call expect_op(')')
        call expect_eos()
        s = new_node(N_SELECT, line, col)
        nodes(s)%name = cname
        nodes(s)%a = sel
        call skip_eos()
        stop_at = block_end()
        if (stop_at /= S_CASE .and. stop_at /= S_END_SELECT) &
                call error_here('only CASE statements can follow SELECT CASE')
        do while (stop_at == S_CASE)
            c = new_node(N_CASE, cur_line(), cur_col())
            p = p + 1
            if (is_word(0, 'default')) then
                p = p + 1
                nodes(c)%ival = 1
            else
                items = new_node(N_ARGLIST, cur_line(), cur_col())
                nodes(c)%a = items
                call expect_op('(')
                do
                    if (failing) exit
                    item = parse_subscript()
                    if (nodes(item)%kind == N_RANGE .and. nodes(item)%c /= 0) &
                            call error_here('a CASE range has the form lo:hi')
                    call add_kid(items, item)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
                call expect_op(')')
            end if
            call construct_name_check('CASE')
            call expect_eos()
            call add_kid(s, c)
            call parse_block(c, stop_at)
            if (failing) return
            if (stop_at /= S_CASE .and. stop_at /= S_END_SELECT) call stray_end(stop_at, 'SELECT', line, col)
        end do
        if (is_word(0, 'endselect')) then
            p = p + 1
        else
            p = p + 2
        end if
        call construct_name_check('END SELECT')
        call expect_eos()
    contains
        subroutine construct_name_check(what)
            character(*), intent(in) :: what

            if (tk(0) /= T_NAME) return
            if (cname == '') call error_here(what // ' has a name, but its SELECT CASE has none')
            if (tx(0) /= cname) call error_here(what // ' name "' // tx(0) // '" does not match "' // cname // '"')
            p = p + 1
        end subroutine
    end function

    ! WHERE (mask) assignment, or the construct WHERE (mask) ... [ELSEWHERE
    ! (mask) ...] [ELSEWHERE ...] END WHERE.
    recursive integer function parse_where() result(s)
        !private
        integer :: line, col, mask, arm, stop_at, st

        line = cur_line()
        col = cur_col()
        p = p + 1
        call expect_op('(')
        mask = parse_expr()
        call expect_op(')')
        s = new_node(N_WHERE, line, col)
        arm = new_node(N_ARM, line, col)
        nodes(arm)%a = mask
        call add_kid(s, arm)
        if (tk(0) /= T_EOS) then
            st = parse_statement()
            if (nodes(st)%kind /= N_ASSIGN) call fail(nodes(st)%line, nodes(st)%col, &
                    'a WHERE statement must contain an assignment', EXIT_SOURCE_ERROR)
            call add_kid(arm, st)
            return
        end if
        p = p + 1
        do
            if (failing) exit
            call parse_block(arm, stop_at)
            if (failing) return
            select case (stop_at)
            case (S_END_WHERE)
                if (is_word(0, 'endwhere')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                call expect_eos()
                exit
            case (S_ELSEWHERE)
                if (nodes(arm)%a == 0) call error_here('ELSEWHERE after a plain ELSEWHERE')
                if (is_word(0, 'elsewhere')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                arm = new_node(N_ARM, cur_line(), cur_col())
                if (is_op(0, '(')) then
                    p = p + 1
                    mask = parse_expr()
                    nodes(arm)%a = mask
                    call expect_op(')')
                end if
                call expect_eos()
                call add_kid(s, arm)
            case default
                call stray_end(stop_at, 'WHERE', line, col)
            end select
        end do
    end function

    recursive integer function parse_if(cname) result(s)
        character(*), intent(in) :: cname
        !private
        integer :: cond, arm, line, col, stop_at, action

        line = cur_line()
        col = cur_col()
        p = p + 1
        call expect_op('(')
        cond = parse_expr()
        call expect_op(')')
        if (cname /= '' .and. .not. (is_word(0, 'then') .and. tk(1) == T_EOS)) &
                call error_here('only an IF construct (IF (...) THEN) can have a construct name')
        if (tk(0) == T_INT) then
            ! Arithmetic IF: IF (e) negative, zero, positive.
            s = new_node(N_ARITH_IF, line, col)
            nodes(s)%a = cond
            do arm = 1, 3
                action = new_node(N_INT, cur_line(), cur_col())
                nodes(action)%ival = label_value()
                call add_kid(s, action)
                if (arm < 3) call expect_op(',')
            end do
            call expect_eos()
            return
        end if
        s = new_node(N_IF, line, col)
        nodes(s)%name = cname
        arm = new_node(N_ARM, line, col)
        nodes(arm)%a = cond
        call add_kid(s, arm)
        if (.not. is_word(0, 'then') .or. tk(1) /= T_EOS) then
            ! Logical IF: one action statement.
            if (tk(0) /= T_NAME) call error_here('expected a statement after IF (...)' // found())
            if (.not. is_op(1, '=')) then
                select case (tx(0))
                case ('if', 'do', 'end', 'enddo', 'endif', 'else', 'elseif', 'program', 'endprogram', &
                            'integer', 'real', 'logical', 'double', 'doubleprecision', 'implicit', 'complex', &
                            'doublecomplex')
                    call error_here('this statement cannot follow a logical IF')
                end select
            end if
            action = parse_statement()
            call add_kid(arm, action)
            return
        end if
        p = p + 1
        call expect_eos()
        do
            if (failing) exit
            call parse_block(arm, stop_at)
            if (failing) return
            select case (stop_at)
            case (S_END_IF)
                if (is_word(0, 'endif')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                call construct_name_after('END IF', .true.)
                call expect_eos()
                exit
            case (S_ELSE_IF)
                if (nodes(arm)%a == 0) call error_here('ELSE IF after ELSE')
                if (is_word(0, 'elseif')) then
                    p = p + 1
                else
                    p = p + 2
                end if
                arm = new_node(N_ARM, cur_line(), cur_col())
                call expect_op('(')
                cond = parse_expr()
                nodes(arm)%a = cond
                call expect_op(')')
                if (.not. is_word(0, 'then')) call error_here('expected THEN' // found())
                p = p + 1
                call construct_name_after('ELSE IF', .false.)
                call expect_eos()
                call add_kid(s, arm)
            case (S_ELSE)
                if (nodes(arm)%a == 0) call error_here('a second ELSE in one IF construct')
                p = p + 1
                call construct_name_after('ELSE', .false.)
                call expect_eos()
                arm = new_node(N_ARM, cur_line(), cur_col())
                call add_kid(s, arm)
            case (S_END_PROGRAM)
                call stray_end(stop_at, 'IF', line, col)
            case default
                call stray_end(stop_at)
            end select
        end do
    contains
        ! The optional construct name after ELSE, ELSE IF ... THEN or END IF,
        ! which must be the IF construct's; END IF of a named IF needs it.
        subroutine construct_name_after(what, required)
            character(*), intent(in) :: what
            logical, intent(in)      :: required

            if (tk(0) == T_NAME) then
                if (cname == '') call error_here(what // ' has a name, but its IF construct has none')
                if (tx(0) /= cname) call error_here(what // ' name "' // tx(0) // '" does not match "' // cname // '"')
                p = p + 1
            else if (required .and. cname /= '') then
                call error_here(what // ' for construct "' // cname // '" requires its name')
            end if
        end subroutine
    end function

    ! The header of FORALL or DO CONCURRENT: ([integer [(kind)] ::] i = lo:hi
    ! [:stride], ... [, mask]), into a and b of s.
    subroutine parse_concurrent_header(s, what)
        integer, intent(in)      :: s
        character(*), intent(in) :: what
        !private
        integer :: h, sp, e

        call expect_op('(')
        if (failing) return
        h = new_node(N_FORALL_SPEC, cur_line(), cur_col())
        nodes(s)%a = h
        if (is_word(0, 'integer') .and. (is_op(1, '::') .or. is_op(1, '('))) then
            nodes(h)%ival = 1
            p = p + 1
            if (is_op(0, '(')) then
                p = p + 1
                if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                e = parse_expr()
                nodes(h)%b = e
                call expect_op(')')
            end if
            call expect_op('::')
        else if (is_op(1, '::')) then
            call error_here('the type in a ' // what // ' header must be INTEGER' // found())
        end if
        do
            if (failing) exit
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                sp = new_node(N_FORALL_SPEC, cur_line(), cur_col())
                nodes(sp)%name = tx(0)
                p = p + 2
                e = parse_expr()
                nodes(sp)%a = e
                call expect_op(':')
                e = parse_expr()
                nodes(sp)%b = e
                if (is_op(0, ':')) then
                    p = p + 1
                    e = parse_expr()
                    nodes(sp)%c = e
                end if
                call add_kid(h, sp)
            else
                if (nkids(h) == 0) call error_here('expected an index, as in ' // what // ' (i = 1:n)' // found())
                e = parse_expr()
                nodes(s)%b = e
                exit
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
    end subroutine

    ! The locality specifiers after the header of DO CONCURRENT (F2018, and
    ! REDUCE F2023): LOCAL (list), LOCAL_INIT (list), SHARED (list), DEFAULT
    ! (NONE) and REDUCE (op : list), in any order; an N_LOCALITY or 0.
    integer function parse_locality() result(loc)
        !private
        integer :: which, op, item
        character(:), allocatable :: word

        loc = 0
        do while (tk(0) == T_NAME .and. is_op(1, '('))
            if (failing) return
            if (loc == 0) loc = new_node(N_LOCALITY, cur_line(), cur_col())
            word = tx(0)
            p = p + 2
            op = 0
            select case (word)
            case ('local'); which = LOC_LOCAL
            case ('local_init'); which = LOC_LOCAL_INIT
            case ('shared'); which = LOC_SHARED
            case ('default')
                if (.not. is_word(0, 'none')) call error_here('expected DEFAULT (NONE)' // found())
                if (nodes(loc)%ival == 1) call error_here('DEFAULT (NONE) is given twice')
                nodes(loc)%ival = 1
                p = p + 1
                call expect_op(')')
                cycle
            case ('reduce')
                which = LOC_REDUCE
                if (tk(0) == T_OP) then
                    select case (tx(0))
                    case ('+'); op = OP_ADD
                    case ('*'); op = OP_MUL
                    case ('.and.'); op = OP_AND
                    case ('.or.'); op = OP_OR
                    case ('.eqv.'); op = OP_EQV
                    case ('.neqv.'); op = OP_NEQV
                    end select
                else if (tk(0) == T_NAME) then
                    select case (tx(0))
                    case ('max'); op = RED_MAX
                    case ('min'); op = RED_MIN
                    case ('iand'); op = RED_IAND
                    case ('ior'); op = RED_IOR
                    case ('ieor'); op = RED_IEOR
                    end select
                end if
                if (op == 0) call error_here('expected a REDUCE operation: +, *, .AND., .OR., .EQV., .NEQV., ' // &
                        'MAX, MIN, IAND, IOR or IEOR' // found())
                p = p + 1
                call expect_op(':')
            case default
                call error_here('expected LOCAL, LOCAL_INIT, SHARED, DEFAULT or REDUCE after the DO CONCURRENT ' // &
                        'header, not "' // word // '"')
                return
            end select
            do
                if (failing) return
                item = new_node(N_NAME, cur_line(), cur_col())
                nodes(item)%name = expect_name('a variable')
                nodes(item)%ival = which
                nodes(item)%op = op
                call add_kid(loc, item)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
        end do
    end function

    ! FORALL (i = lo:hi[:stride], ... [, mask]) assignment, or the construct
    ! of that header, statements and END FORALL [name].
    recursive integer function parse_forall(cname) result(s)
        character(*), intent(in) :: cname
        !private
        integer :: line, col, stop_at, st

        line = cur_line()
        col = cur_col()
        s = new_node(N_FORALL, line, col)
        nodes(s)%name = cname
        p = p + 1
        call parse_concurrent_header(s, 'FORALL')
        if (tk(0) /= T_EOS) then
            ! The FORALL statement: one assignment.
            if (cname /= '') call error_here('only a FORALL construct can have a name')
            st = parse_statement()
            if (nodes(st)%kind /= N_ASSIGN .and. nodes(st)%kind /= N_PTR_ASSIGN) &
                    call fail(nodes(st)%line, nodes(st)%col, 'a FORALL statement must be followed by an assignment', &
                    EXIT_SOURCE_ERROR)
            call add_kid(s, st)
            return
        end if
        p = p + 1
        call parse_block(s, stop_at)
        if (failing) return
        if (stop_at /= S_END_FORALL) call stray_end(stop_at)
        if (is_word(0, 'endforall')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (cname == '') call error_here('END FORALL has a name, but its FORALL has none')
            if (tx(0) /= cname) call error_here('END FORALL name "' // tx(0) // '" does not match "' // cname // '"')
            p = p + 1
        else if (cname /= '') then
            call error_here('END FORALL for construct "' // cname // '" requires its name')
        end if
        call expect_eos()
    end function

    recursive integer function parse_do(cname) result(s)
        character(*), intent(in) :: cname
        !private
        integer :: line, col, var, e, stop_at, target, ios

        line = cur_line()
        col = cur_col()
        p = p + 1
        target = 0
        if (tk(0) == T_INT) then
            call text_int(tx(0), target, ios)
            p = p + 1
        end if
        if (is_op(0, ',')) p = p + 1
        if (tk(0) == T_EOS) then
            s = new_node(N_DO_FOREVER, line, col)
        else if (is_word(0, 'while') .and. is_op(1, '(')) then
            p = p + 2
            s = new_node(N_DO_WHILE, line, col)
            e = parse_expr()
            nodes(s)%a = e
            call expect_op(')')
        else if (is_word(0, 'concurrent') .and. is_op(1, '(')) then
            s = new_node(N_DO_CONCURRENT, line, col)
            p = p + 1
            call parse_concurrent_header(s, 'DO CONCURRENT')
            e = parse_locality()
            nodes(s)%c = e
        else if (is_word(0, 'concurrent')) then
            call error_here('expected ( after DO CONCURRENT')
        else
            s = new_node(N_DO, line, col)
            var = new_node(N_NAME, cur_line(), cur_col())
            nodes(var)%name = expect_name('a DO variable')
            nodes(s)%a = var
            call expect_op('=')
            e = parse_expr()
            nodes(s)%b = e
            call expect_op(',')
            e = parse_expr()
            nodes(s)%c = e
            if (is_op(0, ',')) then
                p = p + 1
                e = parse_expr()
                nodes(s)%d = e
            end if
        end if
        nodes(s)%name = cname
        call expect_eos()
        if (target /= 0) then
            call parse_labeled_body(s, target, line, col)
            return
        end if
        call parse_block(s, stop_at)
        if (failing) return
        if (stop_at == S_END_PROGRAM) call stray_end(stop_at, 'DO', line, col)
        if (stop_at /= S_END_DO) call stray_end(stop_at)
        if (is_word(0, 'enddo')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= cname) call error_here('END DO name "' // tx(0) // '" does not match the DO construct')
            p = p + 1
        else if (cname /= '') then
            call error_here('END DO for construct "' // cname // '" requires its name')
        end if
        call expect_eos()
    end function

    integer function parse_print() result(s)
        !private
        integer :: line, col

        line = cur_line()
        col = cur_col()
        p = p + 1
        s = new_node(N_PRINT, line, col)
        call parse_format_spec(s)
        if (tk(0) == T_EOS) then
            p = p + 1
            return
        end if
        call expect_op(',')
        call parse_items(s)
    end function

    ! The format of PRINT or WRITE: "*" for list-directed output, or a
    ! character literal.
    subroutine parse_format_spec(s)
        integer, intent(in) :: s
        !private
        integer :: f, line, col

        if (is_op(0, '*')) then
            p = p + 1
        else if (tk(0) == T_STR .and. (is_op(1, ',') .or. is_op(1, ')') .or. tk(1) == T_EOS)) then
            f = new_node(N_STR, cur_line(), cur_col())
            nodes(f)%name = tx(0)
            nodes(s)%a = f
            p = p + 1
        else if (tk(0) == T_INT .and. (is_op(1, ',') .or. is_op(1, ')') .or. tk(1) == T_EOS)) then
            ! The label of a FORMAT statement, resolved when the unit ends.
            line = cur_line()
            col = cur_col()
            f = new_node(N_STR, line, col)
            nodes(f)%name = ''
            nodes(s)%a = f
            call add_format(fmt_refs, nfmt_refs, label_value(), f, '', line, col)
        else
            ! A format given by a CHARACTER expression, evaluated at run time.
            f = parse_expr()
            nodes(s)%a = f
        end if
    end subroutine

    ! READ fmt [, items] or READ (control list) [items]. The control list is
    ! a unit, then a format, by position or keyword, and IOSTAT=.
    integer function parse_read() result(s)
        !private
        integer :: line, col, npos, u, v
        logical :: have_fmt

        have_fmt = .false.
        line = cur_line()
        col = cur_col()
        p = p + 1
        s = new_node(N_READ, line, col)
        if (.not. is_op(0, '(')) then
            call parse_format_spec(s)
            if (tk(0) == T_EOS) then
                p = p + 1
                return
            end if
            call expect_op(',')
            call parse_items(s)
            return
        end if
        p = p + 1
        npos = 0
        do
            if (failing) exit
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                select case (tx(0))
                case ('unit')
                    p = p + 2
                    call parse_unit()
                case ('fmt')
                    p = p + 2
                    call parse_format_spec(s)
                    have_fmt = .true.
                case ('nml')
                    ! NML=group: the group as the format (ival = 1).
                    if (have_fmt) call error_here('a namelist READ or WRITE cannot have a format')
                    p = p + 2
                    v = new_node(N_NAME, cur_line(), cur_col())
                    nodes(v)%name = expect_name('a namelist group name')
                    nodes(v)%ival = 1
                    nodes(s)%a = v
                    have_fmt = .true.
                case ('iostat')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%c = v
                case ('advance')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%d = v
                case ('size')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%ival = v
                case ('iomsg')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%op = v
                case ('end', 'err', 'eor')
                    call add_branch(s)
                case ('decimal', 'round', 'blank', 'pad', 'pos')
                    call add_mode(s)
                case ('sign', 'delim', 'leading_zero')
                    call error_here(upper_kw(tx(0)) // '= is only for output, not READ')
                case default
                    call error_here(upper_kw(tx(0)) // '= is not supported yet in READ')
                end select
            else
                npos = npos + 1
                if (npos == 1) then
                    call parse_unit()
                else if (npos == 2) then
                    call parse_format_spec(s)
                    have_fmt = .true.
                else
                    call error_here('unexpected item in the READ control list' // found())
                end if
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        ! Without a format: an unformatted READ.
        if (.not. have_fmt) nodes(s)%name = 'unformatted'
        call expect_op(')')
        if (tk(0) == T_EOS) then
            p = p + 1
            return
        end if
        call parse_items(s)
    contains
        subroutine parse_unit()
            if (is_op(0, '*')) then
                p = p + 1
            else
                u = parse_expr()
                nodes(s)%b = u
            end if
        end subroutine
    end function

    ! WRITE (control list) [items]: a unit (*, a unit number or a CHARACTER
    ! variable for an internal WRITE) and a format, by position or keyword,
    ! then IOSTAT= and ADVANCE=.
    integer function parse_write() result(s)
        !private
        integer :: line, col, u, npos, v
        logical :: have_unit, have_fmt

        line = cur_line()
        col = cur_col()
        p = p + 1
        call expect_op('(')
        s = new_node(N_PRINT, line, col)
        npos = 0
        have_unit = .false.
        have_fmt = .false.
        do
            if (failing) exit
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                select case (tx(0))
                case ('unit')
                    p = p + 2
                    call parse_wunit()
                case ('fmt')
                    p = p + 2
                    call parse_format_spec(s)
                    have_fmt = .true.
                case ('nml')
                    ! NML=group: the group as the format (ival = 1).
                    if (have_fmt) call error_here('a namelist READ or WRITE cannot have a format')
                    p = p + 2
                    v = new_node(N_NAME, cur_line(), cur_col())
                    nodes(v)%name = expect_name('a namelist group name')
                    nodes(v)%ival = 1
                    nodes(s)%a = v
                    have_fmt = .true.
                case ('iostat')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%c = v
                case ('advance')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%d = v
                case ('iomsg')
                    p = p + 2
                    v = parse_expr()
                    nodes(s)%op = v
                case ('err')
                    call add_branch(s)
                case ('decimal', 'sign', 'round', 'delim', 'leading_zero', 'pos')
                    call add_mode(s)
                case ('blank', 'pad', 'size', 'eor', 'end')
                    call error_here(upper_kw(tx(0)) // '= is only for input, not WRITE')
                case default
                    call error_here(upper_kw(tx(0)) // '= is not supported yet in WRITE')
                end select
            else
                npos = npos + 1
                if (npos == 1) then
                    call parse_wunit()
                else if (npos == 2) then
                    call parse_format_spec(s)
                    have_fmt = .true.
                else
                    call error_here('unexpected item in the WRITE control list' // found())
                end if
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        if (.not. have_unit) call error_here('WRITE needs a unit, as in write (*, *)')
        ! Without a format: an unformatted WRITE.
        if (.not. have_fmt) nodes(s)%name = 'unformatted'
        call expect_op(')')
        if (tk(0) == T_EOS) then
            p = p + 1
            return
        end if
        call parse_items(s)
    contains
        subroutine parse_wunit()
            have_unit = .true.
            if (is_op(0, '*')) then
                p = p + 1
            else
                ! A unit number, or a CHARACTER variable for an internal WRITE.
                u = parse_expr()
                nodes(s)%b = u
            end if
        end subroutine
    end function

    ! OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH: a list of
    ! specifiers in parentheses, the first of which may be the unit without
    ! UNIT=; the last four also take a bare unit, as in "rewind 10".
    integer function parse_io_control(kw) result(s)
        character(*), intent(in) :: kw
        !private
        integer :: line, col, e, k, npos

        line = cur_line()
        col = cur_col()
        p = p + 1
        s = new_node(N_IOCTL, line, col)
        nodes(s)%name = kw
        if (.not. is_op(0, '(')) then
            if (kw == 'open' .or. kw == 'close' .or. kw == 'inquire') &
                    call error_here('expected "(" after ' // upper_kw(kw))
            if (tk(0) == T_EOS) call error_here(upper_kw(kw) // ' needs a unit')
            call add_spec('unit')
            call expect_eos()
            return
        end if
        p = p + 1
        npos = 0
        do
            if (failing) exit
            if (tk(0) == T_NAME .and. is_op(1, '=')) then
                p = p + 2
                call add_spec(tx(-2))
            else
                npos = npos + 1
                if (npos > 1) call error_here('expected a specifier such as FILE=' // found())
                call add_spec('unit')
            end if
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_op(')')
        call expect_eos()
    contains
        subroutine add_spec(name)
            character(*), intent(in) :: name

            k = new_node(N_KWARG, cur_line(), cur_col())
            nodes(k)%name = name
            e = parse_expr()
            nodes(k)%a = e
            call add_kid(s, k)
        end subroutine
    end function

    subroutine parse_items(s)
        integer, intent(in) :: s
        !private
        integer :: e

        do
            if (failing) exit
            e = parse_expr()
            call add_kid(s, e)
            if (.not. is_op(0, ',')) exit
            p = p + 1
        end do
        call expect_eos()
    end subroutine

    integer function parse_stop(line, col, is_error) result(s)
        integer, intent(in) :: line, col
        logical, intent(in) :: is_error
        !private
        integer :: e

        s = new_node(N_STOP, line, col)
        if (is_error) nodes(s)%ival = 1
        if (tk(0) /= T_EOS .and. .not. is_op(0, ',')) then
            e = parse_expr()
            nodes(s)%a = e
        end if
        ! Fortran 2018: [, QUIET = scalar-logical-expr], with or without a code
        if (is_op(0, ',')) then
            p = p + 1
            if (tk(0) == T_NAME .and. tx(0) == 'quiet' .and. is_op(1, '=')) then
                p = p + 2
                e = parse_expr()
                nodes(s)%b = e
            else
                call error_here('expected QUIET=')
            end if
        end if
        call expect_eos()
    end function

    ! ---------------------------------------------------------------- expressions
    ! Precedence, lowest first: .eqv./.neqv., .or., .and., .not., relational,
    ! //, binary + -, * /, **.  Unary +/- applies to a whole term at the start
    ! of an expression and, as a GNU extension, after another operator.
    recursive integer function parse_expr() result(e)
        !private
        integer :: rhs, l, c
        character(:), allocatable :: nm

        ! A defined binary operator .name. has the lowest precedence.
        e = parse_eqv()
        do while (is_defined_op(0))
            nm = tx(0)
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_eqv()
            e = binary(OP_DEFINED, e, rhs, l, c)
            nodes(e)%name = nm
        end do
    end function

    ! A .name. operator that is not intrinsic.
    logical function is_defined_op(k)
        integer, intent(in) :: k
        !private
        character(:), allocatable :: t

        is_defined_op = .false.
        if (tk(k) /= T_OP) return
        t = tx(k)
        if (len(t) < 3) return
        if (t(1:1) /= '.' .or. t(len(t):len(t)) /= '.') return
        select case (t)
        case ('.and.', '.or.', '.not.', '.eqv.', '.neqv.', '.nil.')
            return
        end select
        is_defined_op = .true.
    end function

    recursive integer function parse_eqv() result(e)
        !private
        integer :: rhs, l, c, op

        e = parse_or()
        do
            if (failing) exit
            if (is_op(0, '.eqv.')) then
                op = OP_EQV
            else if (is_op(0, '.neqv.')) then
                op = OP_NEQV
            else
                exit
            end if
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_or()
            e = binary(op, e, rhs, l, c)
        end do
    end function

    recursive integer function parse_or() result(e)
        !private
        integer :: rhs, l, c

        e = parse_and()
        do while (is_op(0, '.or.'))
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_and()
            e = binary(OP_OR, e, rhs, l, c)
        end do
    end function

    recursive integer function parse_and() result(e)
        !private
        integer :: rhs, l, c

        e = parse_not()
        do while (is_op(0, '.and.'))
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_not()
            e = binary(OP_AND, e, rhs, l, c)
        end do
    end function

    recursive integer function parse_not() result(e)
        !private
        integer :: operand, l, c

        if (is_op(0, '.not.')) then
            l = cur_line(); c = cur_col()
            p = p + 1
            operand = parse_not()
            e = unary(OP_NOT, operand, l, c)
        else
            e = parse_rel()
        end if
    end function

    recursive integer function parse_rel() result(e)
        !private
        integer :: rhs, op, l, c

        e = parse_concat()
        op = 0
        if (tk(0) == T_OP) then
            select case (tx(0))
            case ('=='); op = OP_EQ
            case ('/='); op = OP_NE
            case ('<'); op = OP_LT
            case ('<='); op = OP_LE
            case ('>'); op = OP_GT
            case ('>='); op = OP_GE
            end select
        end if
        if (op == 0) return
        l = cur_line(); c = cur_col()
        p = p + 1
        rhs = parse_concat()
        e = binary(op, e, rhs, l, c)
        if (tk(0) == T_OP) then
            select case (tx(0))
            case ('==', '/=', '<', '<=', '>', '>=')
                call error_here('relational operators cannot be chained; use parentheses')
            end select
        end if
    end function

    recursive integer function parse_concat() result(e)
        !private
        integer :: rhs, l, c

        e = parse_add()
        do while (is_op(0, '//'))
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_add()
            e = binary(OP_CONCAT, e, rhs, l, c)
        end do
    end function

    recursive integer function parse_add() result(e)
        !private
        integer :: rhs, op, l, c

        if (is_op(0, '-') .or. is_op(0, '+')) then
            l = cur_line(); c = cur_col()
            if (is_op(0, '-')) then
                op = OP_NEG
            else
                op = OP_PLUS
            end if
            p = p + 1
            rhs = parse_mul()
            e = unary(op, rhs, l, c)
        else
            e = parse_mul()
        end if
        do
            if (failing) exit
            if (is_op(0, '+')) then
                op = OP_ADD
            else if (is_op(0, '-')) then
                op = OP_SUB
            else
                exit
            end if
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_mul()
            e = binary(op, e, rhs, l, c)
        end do
    end function

    recursive integer function parse_mul() result(e)
        !private
        integer :: rhs, op, l, c

        e = parse_power()
        do
            if (failing) exit
            if (is_op(0, '*')) then
                op = OP_MUL
            else if (is_op(0, '/')) then
                if (slash_depth > 0 .and. is_op(1, ')')) exit
                op = OP_DIV
            else
                exit
            end if
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_power()
            e = binary(op, e, rhs, l, c)
        end do
    end function

    recursive integer function parse_power() result(e)
        !private
        integer :: rhs, l, c

        e = parse_operand()
        if (is_op(0, '**')) then
            l = cur_line(); c = cur_col()
            p = p + 1
            rhs = parse_power()
            e = binary(OP_POW, e, rhs, l, c)
        end if
    end function

    recursive integer function parse_operand() result(e)
        !private
        integer :: operand, op, l, c

        if (is_op(0, '-') .or. is_op(0, '+')) then
            l = cur_line(); c = cur_col()
            if (is_op(0, '-')) then
                op = OP_NEG
            else
                op = OP_PLUS
            end if
            p = p + 1
            operand = parse_power()
            e = unary(op, operand, l, c)
        else
            e = parse_primary()
        end if
    end function

    recursive integer function parse_primary() result(e)
        !private
        integer :: l, c, sub, r, k_operand, save_p, re, im, kn, u
        character(:), allocatable :: tok

        e = 0
        l = cur_line(); c = cur_col()
        if (is_op(0, '.nil.')) then
            ! .NIL. (F2023): an absent argument, in a conditional argument.
            e = new_node(N_NAME, l, c)
            nodes(e)%name = '$nil'
            p = p + 1
            return
        end if
        if (is_defined_op(0)) then
            ! A defined unary operator has the highest precedence.
            e = new_node(N_UNARY, cur_line(), cur_col())
            nodes(e)%op = OP_DEFINED
            nodes(e)%name = tx(0)
            p = p + 1
            k_operand = parse_primary()
            nodes(e)%a = k_operand
            return
        end if
        select case (tk(0))
        case (T_INT)
            tok = tx(0)
            if (tok(len(tok):) == '_' .and. tk(1) == T_STR) then
                ! A character literal with an integer kind: 1_"text".
                kn = new_node(N_INT, l, c)
                nodes(kn)%name = tok(1:len(tok) - 1)
                e = new_node(N_STR, l, c)
                nodes(e)%name = tx(1)
                nodes(e)%a = kn
                p = p + 2
                return
            end if
            e = new_node(N_INT, l, c)
            nodes(e)%name = tok
            p = p + 1
        case (T_REAL)
            e = new_node(N_REAL, l, c)
            nodes(e)%name = tx(0)
            p = p + 1
        case (T_BOZ)
            e = new_node(N_INT, l, c)
            nodes(e)%name = tx(0)
            nodes(e)%ival = 1
            p = p + 1
        case (T_LOGIC)
            e = new_node(N_LOGIC, l, c)
            tok = tx(0)
            if (tok(1:4) == 'true') nodes(e)%ival = 1
            u = index(tok, '_')
            if (u > 0) then
                ! A kind: .true._1 (N_INT) or .true._lk (N_NAME).
                if (verify(tok(u + 1:), '0123456789') == 0) then
                    kn = new_node(N_INT, l, c)
                else
                    kn = new_node(N_NAME, l, c)
                end if
                nodes(kn)%name = tok(u + 1:)
                nodes(e)%a = kn
            end if
            p = p + 1
        case (T_STR)
            e = new_node(N_STR, l, c)
            nodes(e)%name = tx(0)
            p = p + 1
            if (tk(0) == T_OP .and. is_op(0, '(')) then
                ! A substring of a constant, as in "0123456789"(d:d).
                sub = new_node(N_SUBSTR, cur_line(), cur_col())
                nodes(sub)%a = e
                p = p + 1
                r = parse_subscript()
                if (nodes(r)%kind /= N_RANGE) call error_here('expected a substring range, as in (i:j)')
                nodes(sub)%b = r
                call expect_op(')')
                e = sub
            end if
        case (T_NAME)
            tok = tx(0)
            if (tk(1) == T_STR .and. len(tok) > 1) then
                if (tok(len(tok):) == '_') then
                    ! A character literal with a kind: kind_"text".
                    kn = new_node(N_NAME, l, c)
                    nodes(kn)%name = tok(1:len(tok) - 1)
                    e = new_node(N_STR, l, c)
                    nodes(e)%name = tx(1)
                    nodes(e)%a = kn
                    p = p + 2
                    return
                end if
            end if
            if (is_op(1, '(')) then
                e = new_node(N_CALL, l, c)
                nodes(e)%name = tx(0)
                p = p + 2
                call parse_args(e)
                if (is_op(0, '(') .and. .not. substring_ahead()) then
                    ! t(type parameters)(components): a structure constructor
                    ! of a parameterized derived type (d = the parameters).
                    r = new_node(N_ARGLIST, l, c)
                    call move_kids(e, r)
                    nodes(e)%d = r
                    p = p + 1
                    call parse_args(e)
                end if
                if (is_op(0, '[')) e = parse_image_selector(e)
                call parse_components(e)
                if (is_op(0, '(')) then
                    ! A substring of an array element, as in names(i)(1:3).
                    sub = new_node(N_SUBSTR, cur_line(), cur_col())
                    nodes(sub)%a = e
                    p = p + 1
                    r = parse_subscript()
                    if (nodes(r)%kind /= N_RANGE) call error_here('expected a substring range, as in (i:j)')
                    nodes(sub)%b = r
                    call expect_op(')')
                    e = sub
                end if
            else
                e = new_node(N_NAME, l, c)
                nodes(e)%name = tx(0)
                p = p + 1
                if (is_op(0, '[')) e = parse_image_selector(e)
                call parse_components(e)
            end if
        case default
            if (is_op(0, '(') .and. is_op(1, '/')) then
                p = p + 2
                slash_depth = slash_depth + 1
                e = parse_constructor(l, c, '/')
                slash_depth = slash_depth - 1
            else if (is_op(0, '(')) then
                p = p + 1
                e = parse_expr()
                if (is_op(0, '?')) then
                    ! A conditional expression (F2023): (c ? e : c ? e : e).
                    e = parse_conditional(e, l, c)
                    return
                end if
                if (is_op(0, ',')) then
                    ! (re, im) is a COMPLEX literal; otherwise an implied DO.
                    save_p = p
                    p = p + 1
                    im = 0
                    if (.not. (tk(0) == T_NAME .and. is_op(1, '='))) then
                        im = parse_expr()
                        if (.not. is_op(0, ')')) im = 0
                    end if
                    if (im /= 0) then
                        p = p + 1
                        re = e
                        e = new_node(N_CPLX, l, c)
                        nodes(e)%a = re
                        nodes(e)%b = im
                    else
                        p = save_p
                        e = parse_implied_do(e, l, c)
                    end if
                else
                    call expect_op(')')
                    ! A variable in parentheses is a value, not the variable:
                    ! (x) passed as an argument is a copy.
                    select case (nodes(e)%kind)
                    case (N_NAME, N_CALL, N_COMPONENT, N_SUBSTR)
                        re = e
                        e = new_node(N_UNARY, l, c)
                        nodes(e)%op = OP_PLUS
                        nodes(e)%a = re
                        nodes(e)%ival = 1
                    end select
                end if
            else if (is_op(0, '[')) then
                p = p + 1
                e = parse_constructor(l, c, ']')
            else
                call error_here('expected an expression' // found())
            end if
        end select
    end function

    ! Component selectors after a designator: %name or %name(subscripts),
    ! any number of times; e becomes the last N_COMPONENT.
    recursive subroutine parse_components(e)
        integer, intent(inout) :: e
        !private
        integer :: cpt, sub, r

        do while (is_op(0, '%'))
            p = p + 1
            cpt = new_node(N_COMPONENT, cur_line(), cur_col())
            nodes(cpt)%name = expect_name('a component name')
            nodes(cpt)%a = e
            if (is_op(0, '(')) then
                p = p + 1
                call parse_args(cpt)
                ! An empty argument list: a call, as of a procedure pointer.
                if (nkids(cpt) == 0) nodes(cpt)%ival = -6
            end if
            e = cpt
            if (is_op(0, '(')) then
                ! A substring of a CHARACTER component element: p%names(i)(1:3)
                sub = new_node(N_SUBSTR, cur_line(), cur_col())
                nodes(sub)%a = e
                p = p + 1
                r = parse_subscript()
                if (nodes(r)%kind /= N_RANGE) call error_here('expected a substring range, as in (i:j)')
                nodes(sub)%b = r
                call expect_op(')')
                e = sub
                return
            end if
        end do
    end subroutine

    ! TYPE [, attributes] [::] name [(type parameters)], component
    ! declarations, [CONTAINS bindings], END TYPE [name]. Attributes: PUBLIC,
    ! PRIVATE, EXTENDS(parent), ABSTRACT, BIND(C).
    recursive integer function parse_type_def() result(s)
        !private
        integer :: line, col, d, stop_at, prm, b, lbl
        character(:), allocatable :: tname, attr

        line = cur_line()
        col = cur_col()
        s = new_node(N_TYPEDEF, line, col)
        p = p + 1
        do while (is_op(0, ','))
            p = p + 1
            if (failing) return
            attr = expect_name('a type attribute')
            select case (attr)
            case ('public'); nodes(s)%ival = 2
            case ('private'); nodes(s)%ival = 1
            case ('extends')
                call expect_op('(')
                d = new_node(N_NAME, cur_line(), cur_col())
                nodes(d)%name = expect_name('a parent type')
                nodes(s)%a = d
                call expect_op(')')
            case ('abstract')
                nodes(s)%op = ior(nodes(s)%op, TYPE_ABSTRACT)
            case ('bind')
                p = p - 1
                b = parse_bind_spec()
                nodes(s)%op = ior(nodes(s)%op, TYPE_BIND_C)
            case default
                call error_here('the ' // upper_kw(attr) // ' attribute is not allowed for a type')
            end select
        end do
        if (is_op(0, '::')) p = p + 1
        tname = expect_name('a type name')
        nodes(s)%name = tname
        if (is_op(0, '(')) then
            ! Type parameter names of a parameterized derived type.
            p = p + 1
            prm = new_node(N_ARGLIST, cur_line(), cur_col())
            nodes(s)%b = prm
            do
                if (failing) return
                d = new_node(N_NAME, cur_line(), cur_col())
                nodes(d)%name = expect_name('a type parameter name')
                call add_kid(prm, d)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_op(')')
        end if
        call expect_eos()
        do
            if (failing) exit
            call skip_eos()
            if (failing) return
            if (tk(0) == T_EOF) then
                call error_here('unexpected end of file: missing END TYPE')
                return
            end if
            ! Any statement may have a label; nothing branches to these.
            lbl = read_label()
            if (is_word(0, 'contains') .and. tk(1) == T_EOS) then
                p = p + 2
                call parse_bindings(s)
                exit
            end if
            stop_at = block_end()
            if (stop_at == S_END_TYPE) exit
            if (stop_at /= S_NONE) then
                call fail(line, col, 'this TYPE has no matching END TYPE', EXIT_SOURCE_ERROR)
                return
            end if
            if ((is_word(0, 'private') .or. is_word(0, 'sequence')) .and. tk(1) == T_EOS) then
                ! PRIVATE: the components are PRIVATE unless declared PUBLIC (c = 1).
                if (is_word(0, 'private')) then
                    nodes(s)%c = 1
                else
                    nodes(s)%op = ior(nodes(s)%op, TYPE_SEQUENCE)
                end if
                p = p + 2
                cycle
            end if
            d = parse_statement()
            if (failing) return
            if (nodes(d)%kind /= N_DECL) then
                call fail(nodes(d)%line, nodes(d)%col, 'only component declarations can appear in a type definition', &
                        EXIT_SOURCE_ERROR)
                return
            end if
            call add_kid(s, d)
        end do
        if (failing) return
        if (block_end() /= S_END_TYPE) then
            call fail(line, col, 'this TYPE has no matching END TYPE', EXIT_SOURCE_ERROR)
            return
        end if
        if (is_word(0, 'endtype')) then
            p = p + 1
        else
            p = p + 2
        end if
        if (tk(0) == T_NAME) then
            if (tx(0) /= tname) call error_here('END TYPE name "' // tx(0) // '" does not match "' // tname // '"')
            p = p + 1
        end if
        call expect_eos()
    end function

    ! The type-bound procedures after CONTAINS in a type definition, up to END TYPE:
    ! PROCEDURE [, PASS[(arg)] | NOPASS | PUBLIC | PRIVATE | NON_OVERRIDABLE] [::] b [=> p], ...
    subroutine parse_bindings(t)
        integer, intent(in) :: t
        !private
        integer :: b, nm, flags, pass_arg, iface, lbl
        character(:), allocatable :: attr

        do
            if (failing) exit
            call skip_eos()
            if (failing) return
            if (tk(0) == T_EOF) then
                call error_here('unexpected end of file: missing END TYPE')
                return
            end if
            lbl = read_label()
            if (block_end() == S_END_TYPE) exit
            if (tk(0) /= T_NAME) then
                call error_here('expected a PROCEDURE binding' // found())
                return
            end if
            select case (tx(0))
            case ('private', 'public')
                ! The default accessibility of the bindings (d = 1 for PRIVATE).
                if (tx(0) == 'private') nodes(t)%d = 1
                p = p + 1
                call expect_eos()
                cycle
            case ('generic')
                p = p + 1
                flags = BIND_GENERIC
                do while (is_op(0, ','))
                    p = p + 1
                    attr = expect_name('a binding attribute')
                    select case (attr)
                    case ('public'); flags = ior(flags, BIND_PUBLIC)
                    case ('private'); flags = ior(flags, BIND_PRIVATE)
                    case default; call error_here('the ' // upper_kw(attr) // ' attribute is not allowed for GENERIC')
                    end select
                end do
                call expect_op('::')
                b = new_node(N_BINDING, cur_line(), cur_col())
                nodes(b)%name = generic_name()
                nodes(b)%ival = flags
                call expect_op('=>')
                do
                    if (failing) return
                    nm = new_node(N_NAME, cur_line(), cur_col())
                    nodes(nm)%name = expect_name('a binding name')
                    call add_kid(b, nm)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
                call expect_eos()
                call add_kid(t, b)
                cycle
            case ('final')
                ! FINAL [::] name, ...
                p = p + 1
                if (is_op(0, '::')) p = p + 1
                b = new_node(N_BINDING, cur_line(), cur_col())
                nodes(b)%name = '$final'
                nodes(b)%ival = 8
                do
                    if (failing) exit
                    nm = new_node(N_NAME, cur_line(), cur_col())
                    nodes(nm)%name = expect_name('a final subroutine name')
                    call add_kid(b, nm)
                    if (.not. is_op(0, ',')) exit
                    p = p + 1
                end do
                call expect_eos()
                call add_kid(t, b)
                cycle
            case ('procedure')
                continue
            case default
                call error_here('expected a PROCEDURE binding' // found())
            end select
            p = p + 1
            iface = 0
            if (is_op(0, '(')) then
                p = p + 1
                iface = new_node(N_NAME, cur_line(), cur_col())
                nodes(iface)%name = expect_name('an interface name')
                call expect_op(')')
            end if
            flags = 0
            pass_arg = 0
            do while (is_op(0, ','))
                p = p + 1
                attr = expect_name('a binding attribute')
                select case (attr)
                case ('nopass')
                    flags = ior(flags, BIND_NOPASS)
                case ('pass')
                    flags = ior(flags, BIND_PASS)
                    if (is_op(0, '(')) then
                        p = p + 1
                        pass_arg = new_node(N_NAME, cur_line(), cur_col())
                        nodes(pass_arg)%name = expect_name('an argument name')
                        call expect_op(')')
                    end if
                case ('public')
                    flags = ior(flags, BIND_PUBLIC)
                case ('private')
                    flags = ior(flags, BIND_PRIVATE)
                case ('non_overridable')
                    flags = ior(flags, BIND_NON_OVERRIDABLE)
                case ('deferred')
                    if (iface == 0) call error_here('a DEFERRED binding needs an interface, as in PROCEDURE(name)')
                    flags = ior(flags, BIND_DEFERRED)
                case default
                    call error_here('the ' // upper_kw(attr) // ' binding attribute is not supported')
                end select
            end do
            if (is_op(0, '::')) p = p + 1
            do
                if (failing) exit
                b = new_node(N_BINDING, cur_line(), cur_col())
                nodes(b)%name = expect_name('a binding name')
                nodes(b)%ival = flags
                nodes(b)%b = pass_arg
                nodes(b)%c = iface
                if (iface /= 0 .and. iand(flags, BIND_DEFERRED) == 0) &
                        call error_here('PROCEDURE(interface) bindings must be DEFERRED')
                if (is_op(0, '=>')) then
                    p = p + 1
                    nm = new_node(N_NAME, cur_line(), cur_col())
                    nodes(nm)%name = expect_name('a procedure name')
                    nodes(b)%a = nm
                end if
                call add_kid(t, b)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
            call expect_eos()
        end do
    end subroutine

    ! Array constructor after "[" or "(/"; closer is "]" or "/".
    recursive integer function parse_constructor(l, c, closer) result(e)
        integer, intent(in)      :: l, c
        character(*), intent(in) :: closer
        !private
        integer :: item, kexpr, j, lexpr, lflags

        e = new_node(N_ARRAY_CONS, l, c)
        ! Optional type-spec: [integer ::], [real(8) :: ...], [double precision :: ...], [t :: ...]
        if (tk(0) == T_NAME .and. is_op(1, '::') .and. .not. is_intrinsic_type_word(0)) then
            nodes(e)%op = BASE_DERIVED
            nodes(e)%name = tx(0)
            p = p + 2
        else if (tk(0) == T_NAME) then
            j = -1
            select case (tx(0))
            case ('integer', 'real', 'logical', 'doubleprecision', 'character', 'complex', 'doublecomplex')
                if (is_op(1, '::')) then
                    j = 1
                else if (is_op(1, '(')) then
                    if (is_op(after_parens(1), '::')) j = after_parens(1)
                end if
            case ('double')
                if ((is_word(1, 'precision') .or. is_word(1, 'complex')) .and. is_op(2, '::')) j = 2
            end select
            if (j > 0) then
                select case (tx(0))
                case ('integer'); nodes(e)%op = BASE_INTEGER
                case ('real'); nodes(e)%op = BASE_REAL
                case ('logical'); nodes(e)%op = BASE_LOGICAL
                case ('character'); nodes(e)%op = BASE_CHARACTER
                case ('complex'); nodes(e)%op = BASE_COMPLEX
                case ('doublecomplex'); nodes(e)%op = BASE_DCOMPLEX
                case default
                    nodes(e)%op = BASE_DOUBLE
                    if (is_word(1, 'complex')) nodes(e)%op = BASE_DCOMPLEX
                end select
                if (nodes(e)%op == BASE_CHARACTER) then
                    p = p + 1
                    call parse_char_selector(kexpr, lexpr, lflags)
                    if (lflags /= 0) call error_here('the length in an array constructor must be a value')
                    nodes(e)%a = kexpr
                    nodes(e)%b = lexpr
                    call expect_op('::')
                else if (is_op(1, '(')) then
                    p = p + 2
                    if (is_word(0, 'kind') .and. is_op(1, '=')) p = p + 2
                    kexpr = parse_expr()
                    nodes(e)%a = kexpr
                    call expect_op(')')
                    p = p + 1
                else
                    p = p + j + 1
                end if
            end if
        end if
        if (.not. at_closer()) then
            do
                if (failing) exit
                item = parse_expr()
                call add_kid(e, item)
                if (.not. is_op(0, ',')) exit
                p = p + 1
            end do
        end if
        if (.not. at_closer()) call error_here('expected "' // trim(merge(']  ', '/) ', closer == ']')) // '"' // found())
        p = p + 1
        if (closer == '/') call expect_op(')')
        if (nkids(e) == 0 .and. nodes(e)%op == 0) &
                call error_here('an empty array constructor needs a type, as in [integer ::]')
    contains
        logical function at_closer()
            if (closer == ']') then
                at_closer = is_op(0, ']')
            else
                at_closer = is_op(0, '/') .and. is_op(1, ')')
            end if
        end function
    end function

    ! After "(" first "," : the rest of an implied-DO (items..., var = start, end [, step]).
    recursive integer function parse_implied_do(first, l, c) result(e)
        integer, intent(in) :: first, l, c
        !private
        integer :: item, var, x

        e = new_node(N_IMPLIED_DO, l, c)
        call add_kid(e, first)
        do
            if (failing) exit
            call expect_op(',')
            if (tk(0) == T_NAME .and. is_op(1, '=')) exit
            item = parse_expr()
            call add_kid(e, item)
            if (.not. is_op(0, ',')) call error_here('an implied-DO needs a control "i = start, end"' // &
                    ', or complex literals are not supported yet')
        end do
        var = new_node(N_NAME, cur_line(), cur_col())
        nodes(var)%name = tx(0)
        nodes(e)%a = var
        p = p + 2
        x = parse_expr()
        nodes(e)%b = x
        call expect_op(',')
        x = parse_expr()
        nodes(e)%c = x
        if (is_op(0, ',')) then
            p = p + 1
            x = parse_expr()
            nodes(e)%d = x
        end if
        call expect_op(')')
    end function

    integer function unary(op, a, l, c) result(e)
        integer, intent(in) :: op, a, l, c

        e = new_node(N_UNARY, l, c)
        nodes(e)%op = op
        nodes(e)%a = a
    end function

    integer function binary(op, a, b, l, c) result(e)
        integer, intent(in) :: op, a, b, l, c

        e = new_node(N_BINARY, l, c)
        nodes(e)%op = op
        nodes(e)%a = a
        nodes(e)%b = b
    end function

end module

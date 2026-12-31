!> Front-end tests.
!>  - Golden files: each tests/fixtures/<name>.f90 is parsed (specification
!>    only, recover mode) and its tree dump compared with <name>.ast.
!>    Run with --update to rewrite the golden files after a deliberate change:
!>        fpm test parser -- --update
!>  - Error recovery: a bad file is reported (file, line) without stopping
!>    the process, never loops, and the next file parses normally.
module test_parser_helpers
    use metafor_base, only: diags, &
            n_diags, &
            clear_diags, &
            failing, &
            SEV_ERROR, &
            set_source_name
    use metafor_parser, only: parse_source, &
            parse_file
    use metafor_ast_dump, only: dump_tree
    implicit none
    private
    public :: print_diags, parses, tree_text, fails_at

contains

    subroutine print_diags()
        !private
        integer :: k

        do k = 1, n_diags
            print '(4x,a,":",i0,":",i0,": ",a)', diags(k)%file, diags(k)%line, diags(k)%col, diags(k)%msg
        end do
    end subroutine

    !> Whether file parses (its diagnostics are printed when it does not).
    logical function parses(file) result(ok)
        character(*), intent(in) :: file
        !private
        integer :: root

        call clear_diags()
        root = parse_file(file)
        ok = .not. failing .and. root /= 0
        if (.not. ok) call print_diags()
    end function

    !> The tree dump of file; '' when it does not parse.
    function tree_text(file) result(text)
        character(*), intent(in)  :: file
        character(:), allocatable :: text
        !private
        integer :: root

        text = ''
        call clear_diags()
        root = parse_file(file)
        if (failing .or. root == 0) then
            call print_diags()
            return
        end if
        call dump_tree(root, text)
    end function

    !> Parse src (named name); true when it failed with one error at line
    !> (any line when line is 0).
    logical function fails_at(name, src, line) result(ok)
        character(*), intent(in) :: name, src
        integer, intent(in)      :: line
        !private
        integer :: root, k, nerr, at

        call clear_diags()
        call set_source_name(name)
        root = parse_source(src)
        nerr = 0
        at = -1
        do k = 1, n_diags
            if (diags(k)%severity == SEV_ERROR) then
                nerr = nerr + 1
                if (at < 0) at = diags(k)%line
            end if
        end do
        ok = failing .and. nerr == 1 .and. (line == 0 .or. at == line)
        if (.not. ok) then
            print '(4x,a,l1,a,i0,a,i0)', 'failing=', failing, ' errors=', nerr, ' first at line ', at
            call print_diags()
        end if
    end function

end module

#include <assertion.inc>
TESTPROGRAM(test_parser)
    block
        use metafor_base, only: recover, &
                diags, &
                n_diags, &
                clear_diags, &
                failing, &
                SEV_WARNING, &
                set_source_name
        use metafor_ast
        use metafor_parser, only: parse_source, &
                spec_only
        use metafor_ast_dump, only: dump_json, &
                kind_name
        use metafor_ast_text, only: expr_text
        use test_support, only: matches_golden
        use test_parser_helpers

        character(*), parameter :: LF = achar(10)
        character(*), parameter :: fixtures(*) = [character(16) :: &
                'basic_types', 'generics', 'inheritance', 'math', 'modules', 'polymorphism', 'procedures', &
                'oop', 'pdt', 'submodules', 'interop', 'interfaces', 'coarrays', 'attributes', 'f2018', 'f2023', &
                'spec_only', 'units', 'legacy']
        ! The project's own sources: real code, with executable parts to skip.
        ! (The test programs and the executables are left out: they are
        ! written with the macros of include/.)
#ifdef _FPM
        character(*), parameter :: files(*) = [character(64) :: &
                'src/base.f90', 'src/parser/ast.f90', 'src/parser/lexer.f90', 'src/parser/parser.f90', &
                'src/parser/ast_dump.f90', 'src/parser/ast_text.f90', 'src/text_buffer.f90', &
                'src/sources.f90', 'src/model/model.f90', 'src/model/builder.f90', &
                'src/model/dump.f90', 'src/model/query.f90', 'src/model/diagram.f90', &
                'src/serial/json.f90', 'src/serial/xml.f90', 'src/serial/yaml.f90', 'src/generator.f90', &
                'src/metafor.f90', 'tests/unit/test_support.f90']
        ! Generated reflection code (tests/runtime), parsed in full.
        character(*), parameter :: generated(*) = [character(64) :: &
                'tests/runtime/src/generated/registry.f90', 'tests/runtime/src/generated/shapes__circle_t.f90', &
                'tests/runtime/src/generated/test_basic_types__simple_type7.f90']
#else
        character(*), parameter :: files(*) = [character(64) :: &
                '../../src/base.f90', '../../src/parser/ast.f90', '../../src/parser/lexer.f90', '../../src/parser/parser.f90', &
                '../../src/parser/ast_dump.f90', '../../src/parser/ast_text.f90', '../../src/text_buffer.f90', &
                '../../src/sources.f90', '../../src/model/model.f90', '../../src/model/builder.f90', &
                '../../src/model/dump.f90', '../../src/model/query.f90', '../../src/model/diagram.f90', &
                '../../src/serial/json.f90', '../../src/serial/xml.f90', '../../src/serial/yaml.f90', '../../src/generator.f90', &
                '../../src/metafor.f90', 'test_support.f90']
        ! Generated reflection code (tests/runtime), parsed in full.
        character(*), parameter :: generated(*) = [character(64) :: &
                '../runtime/src/generated/registry.f90', '../runtime/src/generated/shapes__circle_t.f90', &
                '../runtime/src/generated/test_basic_types__simple_type7.f90']
#endif
        ! Truncated and malformed inputs must fail cleanly (no crash, no hang).
        character(64), parameter :: junk(*) = [character(64) :: &
                'module', 'type', 'interface', ')))', 'type :: t' // LF // 'contains' // LF, &
                'subroutine s(', 'program p' // LF // 'if (x) then' // LF, 'module m' // LF // 'contains' // LF, &
                'module m' // LF // 'interface' // LF // '  subroutine s()' // LF, 'enum, bind(c)' // LF // 'enumerator :: a', &
                'submodule (', 'real :: x(', 'integer, dimension(:, :) :: ', 'type(t(', 'use m, only: operator(', &
                'module m' // LF // '  type, extends(', 'block data' // LF, 'x = [1, 2', 'common /a/ x, /', &
                'module m' // LF // 'abstract interface' // LF, 'module procedure', 'character(len=*', '&']
        logical :: update, ok
        integer :: i, k, root, first, id, n, nwarn, nsel, ncase, ops, nguard
        character(256) :: arg
        character(:), allocatable :: got, src

        update = .false.
        do i = 1, command_argument_count()
            call get_command_argument(i, arg)
            if (arg == '--update') update = .true.
        end do
        recover = .true.
        spec_only = .true.

        do i = 1, size(fixtures)
            TEST('golden: ' // trim(fixtures(i)))
#ifdef _FPM
                ASSERT_TRUE(parses('tests/fixtures/' // trim(fixtures(i)) // '.f90'))
                got = tree_text('tests/fixtures/' // trim(fixtures(i)) // '.f90')
                ASSERT_TRUE(matches_golden(got, 'tests/fixtures/' // trim(fixtures(i)) // '.ast', update))
#else
                ASSERT_TRUE(parses('../fixtures/' // trim(fixtures(i)) // '.f90'))
                got = tree_text('../fixtures/' // trim(fixtures(i)) // '.f90')
                ASSERT_TRUE(matches_golden(got, '../fixtures/' // trim(fixtures(i)) // '.ast', update))
#endif
            END_TEST
        end do

        TEST('real sources')
            do k = 1, size(files)
                ASSERT_TRUE(parses(trim(files(k))))
            end do
            spec_only = .false.
            do k = 1, size(files)           ! in full
                ASSERT_TRUE(parses(trim(files(k))))
            end do
            do k = 1, size(generated)       ! generated sources, in full
                ASSERT_TRUE(parses(trim(generated(k))))
            end do
            spec_only = .true.
        END_TEST

        TEST('errors')
            ! missing component name reported at line 3
            src = 'module m' // LF // '  type :: t' // LF // '    integer ::' // LF // '  end type' // LF // 'end module' // LF
            ASSERT_TRUE(fails_at('missing_entity', src, 3))
            ! unterminated string reported at line 2
            src = 'module m' // LF // '  character(*), parameter :: s = "abc' // LF // 'end module' // LF
            ASSERT_TRUE(fails_at('unterminated', src, 2))
            ! missing END MODULE reported
            ASSERT_TRUE(fails_at('missing_end', 'module m' // LF // '  integer :: x' // LF, 0))
            ! unknown attribute reported at line 2
            src = 'module m' // LF // '  real, sparkly :: x' // LF // 'end module' // LF
            ASSERT_TRUE(fails_at('bad_attribute', src, 2))
            ! END name mismatch reported at line 4
            src = 'module m' // LF // 'contains' // LF // '  subroutine s()' // LF // '  end subroutine t' // LF // &
                    'end module' // LF
            ASSERT_TRUE(fails_at('end_mismatch', src, 4))
        END_TEST

        TEST('malformed inputs fail cleanly')
            do k = 1, size(junk)
                call clear_diags()
                call set_source_name('junk')
                root = parse_source(trim(junk(k)) // LF)
                if (.not. failing) print '(4x,a)', 'no error for: ' // trim(junk(k))
                ASSERT_TRUE(failing)
            end do
        END_TEST

        TEST('preprocessor lines are skipped with one warning')
            call clear_diags()
            call set_source_name('pp')
            root = parse_source('#ifdef X' // LF // 'module m' // LF // 'end module' // LF // '#endif' // LF)
            nwarn = 0
            do k = 1, n_diags
                if (diags(k)%severity == SEV_WARNING) nwarn = nwarn + 1
            end do
            ASSERT_FALSE(failing)
            ASSERT_EQ(nwarn, 1)
        END_TEST

        TEST('a good file parses after a failed one')
            ok = fails_at('bad', 'module m' // LF // '  type ::' // LF, 0)
            ASSERT_TRUE(ok)
            call clear_diags()
            root = parse_source('module m' // LF // '  type :: t' // LF // '    real :: x' // LF // '  end type' // LF // &
                    'end module' // LF)
            ASSERT_FALSE(failing)
            ASSERT_EQ(nkids(root), 1)
        END_TEST

        ! A label on any statement (F2018 6.2.5): units, CONTAINS, interface
        ! bodies, END statements. A doubled quote split by a continuation.
        TEST('labels everywhere and a split doubled quote')
            call clear_diags()
            root = parse_source('1 module m' // LF // '2 interface' // LF // '3 subroutine s()' // LF // &
                    '4 end subroutine' // LF // '5 end interface' // LF // &
                    "6 character(*), parameter :: q = 'it'&" // LF // "    &'s'" // LF // &
                    '7 contains' // LF // '8 integer function f()' // LF // '9 f = 1' // LF // &
                    '10 end function' // LF // '11 end module' // LF)
            ASSERT_FALSE(failing)
            got = ''
            do k = 1, node_count()
                if (nodes(k)%kind == N_STR) got = nodes(k)%name
            end do
            ASSERT_STREQ(got, "it's")
        END_TEST

        ! F2023 in executable statements: conditional expressions and
        ! arguments (.NIL. for an absent one), multiple subscripts.
        TEST('F2023 conditional expressions and multiple subscripts')
            spec_only = .false.
            call clear_diags()
            call set_source_name('f2023')
            first = node_count() + 1
            root = parse_source('subroutine s(m, v, x)' // LF // '  integer :: m(:, :), v(2)' // LF // &
                    '  real, optional :: x' // LF // '  print *, (x > 0 ? x : x < 0 ? -x : 0.0)' // LF // &
                    '  call t((present(x) ? x : .nil.))' // LF // '  print *, m(@v), m([1, 1]:[2, 2])' // LF // &
                    'end subroutine' // LF)
            spec_only = .true.
            ASSERT_FALSE(failing)
            got = ''
            do k = first, node_count()
                if (nodes(k)%kind == N_COND .or. nodes(k)%kind == N_MULTI) got = got // expr_text(k) // ';'
            end do
            ASSERT_STREQ(got, '(x > 0 ? x : x < 0 ? -x : 0.0);(present(x) ? x : .nil.);@v;')
        END_TEST

        ! Executable statements ported from sfort: DO CONCURRENT with a typed
        ! header and locality, pointer assignment with bounds, coindexed
        ! objects, SYNC, CRITICAL, LOCK, EVENT, NML= and mode specifiers,
        ! PAUSE, and a structure constructor of a parameterized type.
        TEST('DO CONCURRENT, coarrays, I/O modes and PDT constructors')
            spec_only = .false.
            call clear_diags()
            call set_source_name('ported')
            first = node_count() + 1
            root = parse_source('subroutine s(c, t, m, lk)' // LF // &
                    '  integer :: c[*], i, n, a(4), lk' // LF // '  real, target :: t(10)' // LF // &
                    '  real, pointer :: p(:, :)' // LF // '  namelist /nl/ i, n' // LF // &
                    '  do concurrent (integer(8) :: j = 1:4, j > 1) local(n) default(none) reduce(max: i)' // LF // &
                    '    a(j) = j' // LF // '  end do' // LF // &
                    '  p(1:2, 1:5) => t' // LF // '  c[1] = c[2] + 1' // LF // &
                    '  sync images (*)' // LF // '  sync all (stat=n)' // LF // &
                    '  outer: critical' // LF // '    i = 1' // LF // '  end critical outer' // LF // &
                    '  lock (lk, stat=n)' // LF // '  event wait (lk, until_count=2)' // LF // &
                    '  write (*, nml=nl)' // LF // "  write (*, '(f6.2)', decimal='comma', sign='plus') 1.5" // LF // &
                    "  read (*, *, pad='no') i" // LF // &
                    '  m = mat(4, 2)([1.0, 2.0])' // LF // "  pause 'first'" // LF // 'end subroutine' // LF)
            spec_only = .true.
            ASSERT_FALSE(failing)
            got = ''
            nsel = 0
            do k = first, node_count()
                select case (nodes(k)%kind)
                case (N_DO_CONCURRENT, N_LOCALITY, N_SYNC, N_LOCK, N_EVENT)
                    got = got // kind_name(nodes(k)%kind) // ';'
                case (N_COINDEX)
                    got = got // expr_text(k) // ';'
                case (N_CALL)
                    if (nodes(k)%d /= 0) got = got // expr_text(k) // ';'
                case (N_PTR_ASSIGN)
                    got = got // expr_text(nodes(k)%a) // ';'
                case (N_BLOCK)
                    if (nodes(k)%ival == 2) got = got // 'critical ' // nodes(k)%name // ';'
                case (N_STOP)
                    if (nodes(k)%ival == 2) got = got // 'pause;'
                case (N_PRINT, N_READ)
                    if (nodes(k)%modes /= 0) nsel = nsel + nkids(nodes(k)%modes)
                    if (nodes(k)%a /= 0) then
                        if (nodes(nodes(k)%a)%kind == N_NAME .and. nodes(nodes(k)%a)%ival == 1) got = got // 'nml;'
                    end if
                end select
            end do
            src = 'DO_CONCURRENT;LOCALITY;p(1:2, 1:5);c[1];c[2];SYNC;SYNC;critical outer;' // &
                    'LOCK;EVENT;nml;mat(4, 2)([1.0, 2.0]);pause;'
            ASSERT_STREQ(got, src)
            ASSERT_EQ(nsel, 3)                       ! decimal=, sign=, pad=
        END_TEST

        ! Only the standard component selector %: p.x (a DEC extension) is an error.
        TEST('a period is not a component selector')
            spec_only = .false.
            ok = fails_at('dot', 'subroutine s(u)' // LF // '  type(pt) :: u' // LF // &
                    '  print *, u.x' // LF // 'end subroutine' // LF, 3)
            spec_only = .true.
            ASSERT_TRUE(ok)
            spec_only = .false.
            call clear_diags()
            root = parse_source('subroutine s(u, w)' // LF // '  type(pt) :: u, w' // LF // &
                    '  print *, u%x - w%y, u%x.eq.w%x' // LF // 'end subroutine' // LF)
            spec_only = .true.
            ASSERT_FALSE(failing)
        END_TEST

        ! The JSON dump: kinds, names, decoded fields, links by field name,
        ! kids; names escaped.
        TEST('JSON dump')
            call clear_diags()
            root = parse_source('module m' // LF // '  real(8), allocatable :: x(:)' // LF // &
                    "  character(*), parameter :: q = 'a""b\'" // LF // 'end module' // LF)
            ASSERT_FALSE(failing)
            got = ''
            call dump_json(root, got)
            ASSERT_TRUE(index(got, '"kind": "MODULE", "name": "m", "line": 1, "col": 1') > 0)
            ASSERT_TRUE(index(got, '"info": "real allocatable"') > 0)
            ASSERT_TRUE(index(got, '"kind": {') > 0)
            ASSERT_TRUE(index(got, '"shape": {') > 0)
            ASSERT_TRUE(index(got, '"name": "a\"b\\"') > 0)
            ASSERT_TRUE(got(len(got):) == LF)
        END_TEST

        ! Full parsing: a FORMAT with Hollerith fields over a continuation line
        ! reaches the WRITE that uses it as raw text.
        TEST('FORMAT with Hollerith fields kept as raw text')
            spec_only = .false.
            call clear_diags()
            call set_source_name('format')
            root = parse_source('program p' // LF // '  write (*, 100) 1.0' // LF // &
                    '100 format(/9h value = , f10.3, &' // LF // '         12h (units: m) )' // LF // &
                    'end program' // LF)
            spec_only = .true.
            got = ''
            if (.not. failing) then
                do k = 1, node_count()
                    if (nodes(k)%kind == N_PRINT) then
                        if (nodes(k)%a /= 0) got = nodes(nodes(k)%a)%name
                    end if
                end do
            else
                call print_diags()
            end if
            ASSERT_STREQ(got, '(/9h value = ,f10.3,12h (units: m) )')
        END_TEST

        ! SELECT RANK: named construct, associate name, RANK (n), RANK (*) and
        ! RANK DEFAULT; an array named rank is still assigned to; a CHARACTER
        ! type guard with nested parentheses in its selector.
        TEST('SELECT RANK')
            spec_only = .false.
            call clear_diags()
            call set_source_name('select_rank')
            first = node_count() + 1
            root = parse_source( &
                    'subroutine s(a, x)' // LF // &
                    '  real, intent(in) :: a(..)' // LF // &
                    '  class(*), intent(in) :: x' // LF // &
                    '  integer :: rank(3)' // LF // &
                    '  outer: select rank (b => a)' // LF // &
                    '  rank (0) outer' // LF // &
                    '    rank(1) = 0' // LF // &
                    '  rank (2)' // LF // &
                    '    select rank (a)' // LF // &
                    '    rank (*)' // LF // &
                    '    rankdefault' // LF // &
                    '    end select' // LF // &
                    '  rank default outer' // LF // &
                    '    select type (x)' // LF // &
                    '    type is (character(len=*, kind=kind(''a'')))' // LF // &
                    '    end select' // LF // &
                    '  end select outer' // LF // &
                    'end subroutine' // LF)
            nsel = 0
            ncase = 0
            ops = 0
            nguard = 0
            if (.not. failing) then
                do k = first, node_count()
                    select case (nodes(k)%kind)
                    case (N_SELECT_RANK)
                        nsel = nsel + 1
                        if (nodes(k)%name == 'outer' .and. nodes(k)%c == 0) nsel = -100
                    case (N_RANK_CASE)
                        ncase = ncase + 1
                        ops = ops + 10**(nodes(k)%op - 1)
                    case (N_TYPE_GUARD)
                        if (nodes(k)%name == '$character') nguard = nguard + 1
                    end select
                end do
            else
                call print_diags()
            end if
            ! constructs and RANK (n), RANK (*), RANK DEFAULT cases
            ASSERT_FALSE(failing)
            ASSERT_EQ(nsel, 2)
            ASSERT_EQ(ncase, 5)
            ASSERT_EQ(ops, 212)
            ! TYPE IS (CHARACTER (LEN=*, KIND=KIND(...)))
            ASSERT_EQ(nguard, 1)
            ! a wrong construct name on RANK is reported
            src = 'subroutine s(a)' // LF // '  real :: a(..)' // LF // '  r: select rank (a)' // LF // &
                    '  rank (1) q' // LF // '  end select r' // LF // 'end subroutine' // LF
            ASSERT_TRUE(fails_at('rank_name', src, 4))
            spec_only = .true.
        END_TEST

        TEST('ALLOCATE with an intrinsic type-spec')
            spec_only = .false.
            call clear_diags()
            call set_source_name('allocate')
            first = node_count() + 1
            root = parse_source('subroutine s(n)' // LF // '  integer :: n' // LF // &
                    '  character(:), allocatable :: c' // LF // '  class(*), allocatable :: x, y' // LF // &
                    '  allocate (character(len=n, kind=kind(''a'')) :: c)' // LF // &
                    '  allocate (double precision :: x, stat=n)' // LF // &
                    '  allocate (integer(8) :: y)' // LF // 'end subroutine' // LF)
            spec_only = .true.
            n = 0
            if (.not. failing) then
                do k = first, node_count()
                    if (nodes(k)%kind /= N_ALLOCATE) cycle
                    select case (nodes(k)%name)
                    case ('$character')
                        if (nodes(k)%a /= 0 .and. nodes(k)%b /= 0) n = n + 1
                    case ('$doubleprecision')
                        n = n + 1
                    case ('$integer')
                        if (nodes(k)%a /= 0) n = n + 1
                    end select
                end do
            else
                call print_diags()
            end if
            ASSERT_FALSE(failing)
            ASSERT_EQ(n, 3)
        END_TEST

        TEST('STOP and ERROR STOP with QUIET=')
            spec_only = .false.
            call clear_diags()
            call set_source_name('stop')
            first = node_count() + 1
            root = parse_source('subroutine s(code, q)' // LF // '  integer :: code' // LF // &
                    '  logical :: q' // LF // '  if (q) stop' // LF // '  if (q) stop 3' // LF // &
                    '  if (q) stop code, quiet=.true.' // LF // '  if (q) stop, quiet=q' // LF // &
                    '  if (q) error stop ''x'', quiet=.not. q' // LF // '  error stop' // LF // &
                    'end subroutine' // LF)
            n = 0
            if (.not. failing) then
                do k = first, node_count()
                    if (nodes(k)%kind /= N_STOP) cycle
                    n = n + 1
                    ! the 6 statements: code, QUIET= and ERROR in turn
                    select case (n)
                    case (1); ASSERT_TRUE(nodes(k)%a == 0 .and. nodes(k)%b == 0 .and. nodes(k)%ival == 0)
                    case (2); ASSERT_TRUE(nodes(k)%a /= 0 .and. nodes(k)%b == 0)
                    case (3); ASSERT_TRUE(nodes(k)%a /= 0 .and. nodes(k)%b /= 0)
                    case (4); ASSERT_TRUE(nodes(k)%a == 0 .and. nodes(k)%b /= 0)
                    case (5); ASSERT_TRUE(nodes(k)%a /= 0 .and. nodes(k)%b /= 0 .and. nodes(k)%ival == 1)
                    case (6); ASSERT_TRUE(nodes(k)%a == 0 .and. nodes(k)%b == 0 .and. nodes(k)%ival == 1)
                    end select
                end do
            else
                call print_diags()
            end if
            ASSERT_FALSE(failing)
            ASSERT_EQ(n, 6)
            ! another specifier is an error, at its line
            src = 'subroutine s()' // LF // '  stop 1, loud=.true.' // LF // 'end subroutine' // LF
            ASSERT_TRUE(fails_at('stop_loud', src, 2))
            spec_only = .true.
        END_TEST

        ! new_node called with components of nodes as arguments while the pool
        ! grows (as normalize_spec does): the arguments must not dangle.
        TEST('node pool grows with node fields as arguments')
            call reset_nodes()
            first = new_node(N_NAME, 7, 9)
            ok = .true.
            do i = 1, 5000
                id = new_node(nodes(first)%kind, nodes(first)%line, nodes(first)%col)
                if (nodes(id)%kind /= N_NAME .or. nodes(id)%line /= 7 .or. nodes(id)%col /= 9) ok = .false.
            end do
            ASSERT_TRUE(ok)
            ASSERT_GE(node_count(), 5001)
        END_TEST
    end block
END_TESTPROGRAM

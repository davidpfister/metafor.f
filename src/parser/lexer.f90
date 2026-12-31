! SPDX-License-Identifier: MIT
!> @file
!! @defgroup group_lexer Lexer
!! Splits free-form Fortran source into tokens.
!!
!! The lexer turns source text into a flat list of tokens, each with a kind
!! (`T_*`), its text, and the line and column where it starts. Statements
!! end with a `T_EOS` token, whether they end at a newline or a semicolon,
!! and the list ends with `T_EOF`. The parser (@ref group_parser) reads the
!! list.
!!
!! Features:
!! - the whole free-form token syntax: continuation lines (also inside
!!   names and character literals), comments, semicolons, kind suffixes,
!!   BOZ constants and dotted operators;
!! - normalized text: names and keywords in lower case, `.eq.` and the
!!   other dotted relational operators as `==`, `/=`, `<`, ...;
!! - character literals reduced to their value (quotes removed, doubled
!!   quotes made single);
!! - CRLF line ends, a UTF-8 byte order mark, and `$` in names;
!! - kinds of character and logical literals (`ck_'x'`, `1_'x'`,
!!   `.true._1`), the exponent letter `Q`, and `.nil.` (F2023).
!!
!! @par Design decisions
!! The texts of all tokens share one character buffer, and token `i` is a
!! slice of it: a large file makes a few allocations rather than one per
!! token.
!!
!! @par Limitations
!! Fixed form is not supported. Lines starting with `#` (preprocessor
!! directives) are skipped with one warning per file; macros are not
!! expanded.
!!
!! @section lexer_examples Examples
!!
!! 1. Print the tokens of a statement:
!! @code{.f90}
!!    type(token_list) :: tl
!!    integer :: i
!!
!!    call tokenize('real(dp) :: x = 1.0_dp', tl)
!!    do i = 1, tl%n
!!        print '(i0,1x,a)', tl%kind(i), tl%str(i)
!!    end do
!!    ! real ( dp ) :: x = 1.0_dp, then T_EOS and T_EOF
!!    ...
!! @endcode
!!
!! 2. Find the end of the first statement:
!! @code{.f90}
!!    i = 1
!!    do while (tl%kind(i) /= T_EOS)
!!        i = i + 1
!!    end do
!!    ...
!! @endcode
module metafor_lexer
    use metafor_base, only: lower, &
            die, &
            warn, &
            EXIT_SOURCE_ERROR
    implicit none
    private
    public :: token_list, tokenize, T_EOF, T_EOS, T_NAME, T_INT, T_REAL, T_STR, T_OP, T_LOGIC, T_BOZ

    !> Token kind: the end of the source.
    !! @ingroup group_lexer
    integer, parameter :: T_EOF = 0, T_EOS = 1, T_NAME = 2, T_INT = 3, T_REAL = 4, &
            T_STR = 5, T_OP = 6, T_LOGIC = 7, T_BOZ = 8
    !> @var t_eos
    !! Token kind: the end of a statement (a newline or `;`); its text is empty.
    !! @ingroup group_lexer
    !> @var t_name
    !! Token kind: a name or keyword, in lower case.
    !! @ingroup group_lexer
    !> @var t_int
    !! Token kind: an integer literal, with its kind suffix, in lower case.
    !! @ingroup group_lexer
    !> @var t_real
    !! Token kind: a real literal, with its exponent and kind suffix, in lower case.
    !! @ingroup group_lexer
    !> @var t_str
    !! Token kind: a character literal; its text is the value, without the quotes.
    !! @ingroup group_lexer
    !> @var t_op
    !! Token kind: an operator or punctuation, such as `(`, `::`, `=>`, `==` or `.myop.`.
    !! @ingroup group_lexer
    !> @var t_logic
    !! Token kind: a logical literal; its text is `true` or `false`.
    !! @ingroup group_lexer
    !> @var t_boz
    !! Token kind: a BOZ constant such as `z'ff'`, in lower case.
    !! @ingroup group_lexer


    !> The tokens of a source text.
    !!
    !! Token `i`, for `i` from 1 to `n`, has the kind `kind(i)`, starts at
    !! `line(i)` and `col(i)` and has the text `str(i)`. The texts live in one
    !! buffer: token `i` is `text(first(i):last(i))`.
    !!
    !! @section token_list_examples Examples
    !! @code{.f90}
    !!    call tokenize('x = a .eq. b', tl)
    !!    print '(a)', tl%str(4)        ! ==
    !!    print '(i0)', tl%col(4)       ! 7
    !!    ...
    !! @endcode
    !!
    !! @ingroup group_lexer
    type :: token_list
        integer :: n = 0 !< The number of tokens.
        integer, allocatable :: kind(:), line(:), col(:), first(:), last(:)
        character(:), allocatable :: text
        integer :: ntext = 0
    contains
        procedure :: str => token_str
    end type

    character(*), parameter :: LF = achar(10), TAB = achar(9), CR = achar(13)

contains

    !> Returns the text of a token.
    !!
    !! @param[in] self
    !!   The token list.
    !! @param[in] i
    !!   The token, from 1 to `self%n`.
    !! @return The text of token `i`.
    !!
    !! @ingroup group_lexer
    function token_str(self, i) result(s)
        class(token_list), intent(in) :: self
        integer, intent(in)           :: i
        character(:), allocatable     :: s

        s = self%text(self%first(i):self%last(i))
    end function

    subroutine push(tl, kind, text, line, col)
        type(token_list), intent(inout) :: tl
        integer, intent(in)             :: kind, line, col
        character(*), intent(in)        :: text
        !private
        integer, allocatable :: tmp(:)
        character(:), allocatable :: tbuf
        integer :: cap

        if (.not. allocated(tl%kind)) then
            allocate(tl%kind(1024), tl%line(1024), tl%col(1024), tl%first(1024), tl%last(1024))
            allocate(character(4096) :: tl%text)
        end if
        cap = size(tl%kind)
        if (tl%n == cap) then
            call grow(tl%kind); call grow(tl%line); call grow(tl%col)
            call grow(tl%first); call grow(tl%last)
        end if
        do while (tl%ntext + len(text) > len(tl%text))
            allocate(character(2 * len(tl%text)) :: tbuf)
            tbuf(1:tl%ntext) = tl%text(1:tl%ntext)
            call move_alloc(tbuf, tl%text)
        end do
        tl%n = tl%n + 1
        tl%kind(tl%n) = kind
        tl%line(tl%n) = line
        tl%col(tl%n) = col
        tl%first(tl%n) = tl%ntext + 1
        tl%text(tl%ntext + 1:tl%ntext + len(text)) = text
        tl%ntext = tl%ntext + len(text)
        tl%last(tl%n) = tl%ntext
    contains
        subroutine grow(a)
            integer, allocatable, intent(inout) :: a(:)

            allocate(tmp(2 * size(a)))
            tmp(1:size(a)) = a
            call move_alloc(tmp, a)
        end subroutine
    end subroutine

    logical function is_letter(c)
        character, intent(in) :: c

        is_letter = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
    end function

    logical function is_digit(c)
        character, intent(in) :: c

        is_digit = c >= '0' .and. c <= '9'
    end function

    ! Name characters; "$" is a common extension (DEC, gfortran -fdollar-ok).
    logical function is_name_char(c)
        character, intent(in) :: c

        is_name_char = is_letter(c) .or. is_digit(c) .or. c == '_' .or. c == '$'
    end function

    ! The first character of a name: a letter, or "$" and "_" (extensions,
    ! and unexpanded preprocessor macros such as __FILE__).
    logical function is_name_start(c)
        character, intent(in) :: c

        is_name_start = is_letter(c) .or. c == '$' .or. c == '_'
    end function

    logical function is_dot_word(w)
        character(*), intent(in) :: w

        select case (w)
        case ('eq', 'ne', 'lt', 'le', 'gt', 'ge', 'and', 'or', 'not', 'eqv', 'neqv', 'true', 'false', 'nil')
            is_dot_word = .true.
        case default
            is_dot_word = .false.
        end select
    end function

    ! If src(i) is '.' starting a dotted operator or logical literal, return the
    ! lower-case word between the dots and the index just past the closing dot.
    subroutine dot_word(src, i, word, next)
        character(*), intent(in)               :: src
        integer, intent(in)                    :: i
        character(:), allocatable, intent(out) :: word
        integer, intent(out)                   :: next
        !private
        integer :: j

        word = ''
        next = 0
        j = i + 1
        do while (j <= len(src))
            if (.not. is_letter(src(j:j))) exit
            j = j + 1
        end do
        if (j > i + 1 .and. j <= len(src)) then
            if (src(j:j) == '.') then
                ! A known operator or logical literal, or a defined operator .name.
                if (is_dot_word(lower(src(i + 1:j - 1))) .or. j - i - 1 <= 63) then
                    word = lower(src(i + 1:j - 1))
                    next = j + 1
                end if
            end if
        end if
    end subroutine

    ! True when only blanks or a comment follow position i on its line; with
    ! strict (inside a character literal) only blanks, as a continued
    ! character context cannot be followed by commentary.
    logical function rest_blank(src, i, strict)
        character(*), intent(in)      :: src
        integer, intent(in)           :: i
        logical, intent(in), optional :: strict
        !private
        integer :: j
        logical :: no_comment

        no_comment = .false.
        if (present(strict)) no_comment = strict
        rest_blank = .true.
        do j = i, len(src)
            if (src(j:j) == LF) return
            if (src(j:j) == '!' .and. .not. no_comment) return
            if (src(j:j) /= ' ' .and. src(j:j) /= TAB) then
                rest_blank = .false.
                return
            end if
        end do
    end function

    ! After a continuation '&' at index i, move to the first significant
    ! character of the next noncomment line, skipping an optional leading '&'.
    ! With in_string, blanks before the continued text belong to the string
    ! unless a leading '&' is present.
    subroutine continue_line(src, i, line, line_start, in_string)
        character(*), intent(in) :: src
        integer, intent(inout)   :: i, line, line_start
        logical, intent(in)      :: in_string
        !private
        integer :: j

        do
            do while (i <= len(src))
                if (src(i:i) == LF) exit
                i = i + 1
            end do
            if (i > len(src)) then
                call die(line, 1, 'continuation line expected after "&"', EXIT_SOURCE_ERROR)
                return
            end if
            i = i + 1
            line = line + 1
            line_start = i
            j = i
            do while (j <= len(src))
                if (src(j:j) /= ' ' .and. src(j:j) /= TAB) exit
                j = j + 1
            end do
            if (j > len(src)) then
                call die(line, 1, 'continuation line expected after "&"', EXIT_SOURCE_ERROR)
                i = len(src) + 1
                return
            end if
            if (src(j:j) == LF .or. src(j:j) == '!') cycle
            if (src(j:j) == '&') then
                i = j + 1
            else if (.not. in_string) then
                i = j
            end if
            return
        end do
    end subroutine

    !> Splits free-form source into tokens.
    !!
    !! Carriage returns are dropped first, so CRLF line ends work. Lines
    !! starting with `#` are skipped, with one warning for the file. A
    !! malformed token, such as an unterminated character literal, is
    !! reported with @ref metafor_base::die "die".
    !!
    !! @param[in] src
    !!   The source text, with lines separated by newlines.
    !! @param[out] tl
    !!   The tokens, ending with `T_EOS` and `T_EOF`.
    !!
    !! @ingroup group_lexer
    subroutine tokenize(src, tl)
        character(*), intent(in)      :: src
        type(token_list), intent(out) :: tl
        !private
        character(:), allocatable :: clean
        integer :: i, k

        if (index(src, CR) == 0) then
            call tokenize_text(src, tl)
            return
        end if
        allocate(character(len(src)) :: clean)
        k = 0
        do i = 1, len(src)
            if (src(i:i) == CR) cycle
            k = k + 1
            clean(k:k) = src(i:i)
        end do
        call tokenize_text(clean(1:k), tl)
    end subroutine

    subroutine tokenize_text(src, tl)
        character(*), intent(in)        :: src
        type(token_list), intent(inout) :: tl
        !private
        integer :: i, n, line, line_start, start, col, next, j, line2, start2
        character :: c, q
        character(:), allocatable :: word, buf, nm
        logical :: is_real, pp_warned

        n = len(src)
        i = 1
        if (n >= 3) then
            ! A UTF-8 byte order mark.
            if (src(1:3) == achar(239) // achar(187) // achar(191)) i = 4
        end if
        line = 1
        line_start = 1
        pp_warned = .false.
        do while (i <= n)
            c = src(i:i)
            col = i - line_start + 1
            if (c == ' ' .or. c == TAB .or. c == achar(12) .or. c == achar(11)) then
                i = i + 1
            else if (c == LF) then
                call push(tl, T_EOS, '', line, col)
                i = i + 1
                line = line + 1
                line_start = i
            else if (c == '!') then
                do while (i <= n)
                    if (src(i:i) == LF) exit
                    i = i + 1
                end do
            else if (c == ';') then
                call push(tl, T_EOS, '', line, col)
                i = i + 1
            else if (c == '&') then
                if (.not. rest_blank(src, i + 1)) then
                    call bad('"&" is only valid at the end or start of a line')
                    exit
                end if
                call continue_line(src, i, line, line_start, .false.)
            else if (is_name_start(c)) then
                start = i
                nm = ''
                do while (i <= n)
                    if (is_name_char(src(i:i))) then
                        i = i + 1
                    else if (src(i:i) == '&' .and. splits_token(i)) then
                        ! A name split by a continuation: "len&" then "&gth".
                        nm = nm // src(start:i - 1)
                        call continue_line(src, i, line, line_start, .false.)
                        start = i
                    else
                        exit
                    end if
                end do
                nm = nm // src(start:i - 1)
                if (len(nm) == 1 .and. i == start + 1 .and. i <= n) then
                    if (index('bozBOZ', c) > 0 .and. (src(i:i) == "'" .or. src(i:i) == '"')) then
                        ! A BOZ constant: b'0101', o'17', z"ff".
                        q = src(i:i)
                        i = i + 1
                        do while (i <= n)
                            if (src(i:i) == q .or. src(i:i) == LF) exit
                            i = i + 1
                        end do
                        if (i > n) then
                            call bad('unterminated BOZ constant')
                            exit
                        end if
                        if (src(i:i) /= q) then
                            call bad('unterminated BOZ constant')
                            exit
                        end if
                        i = i + 1
                        call push(tl, T_BOZ, lower(src(start:i - 1)), line, col)
                        cycle
                    end if
                end if
                call push(tl, T_NAME, lower(nm), line, col)
                if (format_follows()) then
                    ! A labeled FORMAT statement: its specification is kept as
                    ! raw text (one T_STR token, parentheses included), so that
                    ! Hollerith and other edit descriptors need no tokenizing.
                    call read_format()
                end if
            else if (is_digit(c) .or. (c == '.' .and. i < n .and. is_digit(src(min(i + 1, n):min(i + 1, n))))) then
                start = i
                is_real = .false.
                do while (i <= n)
                    if (.not. is_digit(src(i:i))) exit
                    i = i + 1
                end do
                if (i <= n) then
                    if (src(i:i) == '.') then
                        call dot_word(src, i, word, next)
                        if (next == 0) then
                            is_real = .true.
                            i = i + 1
                            do while (i <= n)
                                if (.not. is_digit(src(i:i))) exit
                                i = i + 1
                            end do
                        end if
                    end if
                end if
                if (i < n) then
                    ! E, D, and Q for REAL(16) (a GNU extension).
                    if (index('eEdDqQ', src(i:i)) > 0) then
                        if (is_digit(src(i + 1:i + 1))) then
                            is_real = .true.
                            i = i + 1
                        else if (i + 1 < n .and. index('+-', src(i + 1:i + 1)) > 0) then
                            if (is_digit(src(i + 2:i + 2))) then
                                is_real = .true.
                                i = i + 2
                            end if
                        end if
                        if (is_real) then
                            do while (i <= n)
                                if (.not. is_digit(src(i:i))) exit
                                i = i + 1
                            end do
                        end if
                    end if
                end if
                if (i < n) then
                    if (src(i:i) == '_' .and. is_name_char(src(i + 1:i + 1))) then
                        i = i + 1
                        do while (i <= n)
                            if (.not. is_name_char(src(i:i))) exit
                            i = i + 1
                        end do
                    else if (.not. is_real .and. src(i:i) == '_' .and. index('"''', src(i + 1:i + 1)) > 0) then
                        ! The kind of a character literal, 1_'text': the token
                        ! keeps the "_" for the parser.
                        i = i + 1
                    end if
                end if
                if (is_real) then
                    call push(tl, T_REAL, lower(src(start:i - 1)), line, col)
                else
                    call push(tl, T_INT, lower(src(start:i - 1)), line, col)
                end if
            else if (c == '"' .or. c == "'") then
                q = c
                buf = ''
                i = i + 1
                do
                    if (i > n) then
                        call bad('unterminated character literal')
                        exit
                    end if
                    if (src(i:i) == LF) then
                        call bad('unterminated character literal')
                        exit
                    end if
                    if (src(i:i) == q) then
                        if (i < n) then
                            if (src(i + 1:i + 1) == q) then
                                buf = buf // q
                                i = i + 2
                                cycle
                            end if
                            if (src(i + 1:i + 1) == '&' .and. rest_blank(src, i + 2)) then
                                ! A doubled quote split by a continuation, 'it'& then
                                ! &'s', is one quote, as gfortran reads it.
                                j = i + 1
                                line2 = line
                                start2 = line_start
                                call continue_line(src, j, line2, start2, .false.)
                                if (j > 1 .and. j <= n) then
                                    if (src(j - 1:j - 1) == '&' .and. src(j:j) == q) then
                                        buf = buf // q
                                        i = j + 1
                                        line = line2
                                        line_start = start2
                                        cycle
                                    end if
                                end if
                            end if
                        end if
                        i = i + 1
                        exit
                    else if (src(i:i) == '&' .and. rest_blank(src, i + 1, strict=.true.)) then
                        call continue_line(src, i, line, line_start, .true.)
                    else
                        ! Up to the next character that may end the literal:
                        ! appended one by one, flang (23 at least) takes room
                        ! for buf on the stack at each one.
                        start = i
                        i = i + 1
                        do while (i <= n)
                            if (src(i:i) == q .or. src(i:i) == '&' .or. src(i:i) == LF) exit
                            i = i + 1
                        end do
                        buf = buf // src(start:i - 1)
                    end if
                end do
                if (i > n + 1) exit
                call push(tl, T_STR, buf, line, col)
            else if (c == '.') then
                call dot_word(src, i, word, next)
                if (next == 0 .and. i < n) then
                    if (src(i + 1:i + 1) == '.') then
                        ! ".." in an assumed-rank declaration, dimension(..).
                        call push(tl, T_OP, '..', line, col)
                        i = i + 2
                        cycle
                    end if
                end if
                if (next == 0) then
                    ! Not an operator: a lone "." for the parser to report.
                    call push(tl, T_OP, '.', line, col)
                    i = i + 1
                    cycle
                end if
                select case (word)
                case ('true', 'false')
                    if (next < n) then
                        if (src(next:next) == '_' .and. is_name_char(src(next + 1:next + 1))) then
                            ! A kind: .true._1, .false._lk (the token is word_kind).
                            start = next
                            next = next + 1
                            do while (next <= n)
                                if (.not. is_name_char(src(next:next))) exit
                                next = next + 1
                            end do
                            word = word // lower(src(start:next - 1))
                        end if
                    end if
                    call push(tl, T_LOGIC, word, line, col)
                case ('eq'); call push(tl, T_OP, '==', line, col)
                case ('ne'); call push(tl, T_OP, '/=', line, col)
                case ('lt'); call push(tl, T_OP, '<', line, col)
                case ('le'); call push(tl, T_OP, '<=', line, col)
                case ('gt'); call push(tl, T_OP, '>', line, col)
                case ('ge'); call push(tl, T_OP, '>=', line, col)
                case default
                    call push(tl, T_OP, '.' // word // '.', line, col)
                end select
                i = next
            else
                if (i < n) then
                    select case (src(i:i + 1))
                    case ('**', '//', '==', '/=', '<=', '>=', '=>', '::')
                        call push(tl, T_OP, src(i:i + 1), line, col)
                        i = i + 2
                        cycle
                    end select
                end if
                if (c == '#' .and. col == 1) then
                    if (.not. pp_warned) call warn(line, col, 'preprocessor lines are ignored; ' // &
                            'preprocess the file first for exact results')
                    pp_warned = .true.
                    do while (i <= n)
                        if (src(i:i) == LF) exit
                        i = i + 1
                    end do
                    cycle
                end if
                ! Any other character becomes a token too: an error only where
                ! the parser looks at it (not in skipped executable statements).
                call push(tl, T_OP, c, line, col)
                i = i + 1
            end if
        end do
        call push(tl, T_EOS, '', line, max(1, i - line_start + 1))
        call push(tl, T_EOF, '', line, max(1, i - line_start + 1))
    contains
        ! Whether the '&' at k continues the token before it: only blanks or
        ! a comment follow it, and the next noncomment line resumes with '&'
        ! directly followed by a name character.
        logical function splits_token(k)
            integer, intent(in) :: k
            !private
            integer :: j

            splits_token = .false.
            if (.not. rest_blank(src, k + 1)) return
            j = k
            do
                do while (j <= n)
                    if (src(j:j) == LF) exit
                    j = j + 1
                end do
                j = j + 1
                do while (j <= n)
                    if (src(j:j) /= ' ' .and. src(j:j) /= TAB) exit
                    j = j + 1
                end do
                if (j > n) return
                if (src(j:j) == LF .or. src(j:j) == '!') cycle
                if (src(j:j) /= '&' .or. j >= n) return
                splits_token = is_name_char(src(j + 1:j + 1))
                return
            end do
        end function

        ! Whether the name just pushed is FORMAT starting a labeled statement,
        ! with "(" next.
        logical function format_follows()
            !private
            integer :: j

            format_follows = .false.
            if (tl%n < 2) return
            if (tl%text(tl%first(tl%n):tl%last(tl%n)) /= 'format') return
            if (tl%kind(tl%n - 1) /= T_INT) return
            if (tl%n > 2) then
                if (tl%kind(tl%n - 2) /= T_EOS) return
            end if
            j = i
            do while (j <= n)
                if (src(j:j) /= ' ' .and. src(j:j) /= TAB) exit
                j = j + 1
            end do
            if (j <= n) format_follows = src(j:j) == '('
        end function

        ! The text of a FORMAT specification from "(" to the end of the
        ! statement, over continuation lines; nH Hollerith fields are copied
        ! as they are.
        subroutine read_format()
            !private
            character(:), allocatable :: f
            character :: qq
            integer :: fline, fcol, k, cnt
            logical :: in_q

            do while (src(i:i) /= '(')
                i = i + 1
            end do
            fline = line
            fcol = i - line_start + 1
            f = ''
            in_q = .false.
            qq = ' '
            do while (i <= n)
                c = src(i:i)
                if (in_q) then
                    f = f // c
                    if (c == qq) in_q = .false.
                    if (c == LF) exit
                    i = i + 1
                    cycle
                end if
                if (c == LF .or. c == ';' .or. c == '!') exit
                if (c == '&' .and. rest_blank(src, i + 1)) then
                    call continue_line(src, i, line, line_start, .false.)
                    cycle
                end if
                if (c == '"' .or. c == "'") then
                    in_q = .true.
                    qq = c
                    f = f // c
                    i = i + 1
                    cycle
                end if
                if (is_digit(c)) then
                    ! nH followed by n characters, after "(", "," or "/".
                    k = i
                    do while (k <= n)
                        if (.not. is_digit(src(k:k))) exit
                        k = k + 1
                    end do
                    if (k <= n) then
                        if ((src(k:k) == 'h' .or. src(k:k) == 'H') .and. hollerith_context(f)) then
                            read(src(i:k - 1), *) cnt
                            f = f // src(i:min(n, k + cnt))
                            i = k + cnt + 1
                            cycle
                        end if
                    end if
                    f = f // src(i:k - 1)
                    i = k
                    cycle
                end if
                if (c /= ' ' .and. c /= TAB) f = f // c
                i = i + 1
            end do
            call push(tl, T_STR, f, fline, fcol)
        end subroutine

        logical function hollerith_context(f)
            character(*), intent(in) :: f

            hollerith_context = .false.
            if (len(f) == 0) return
            hollerith_context = index('(,/', f(len(f):len(f))) > 0
        end function

        ! A lexical error: report it and stop (die returns in recover mode).
        subroutine bad(msg)
            character(*), intent(in) :: msg

            call die(line, col, msg, EXIT_SOURCE_ERROR)
            i = n + 2
        end subroutine
    end subroutine

end module

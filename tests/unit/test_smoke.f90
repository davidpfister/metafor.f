!> Smoke test: the sfort front end parses a module with a derived type.
module test_smoke_helpers
    use metafor_ast, only: nodes, nkids, kid, N_DECL
    implicit none
    private
    public :: count_decls

contains

    !> The number of declarations among the children of node t.
    integer function count_decls(t) result(n)
        integer, intent(in) :: t
        !private
        integer :: k

        n = 0
        do k = 1, nkids(t)
            if (nodes(kid(t, k))%kind == N_DECL) n = n + 1
        end do
    end function

end module

#include <assertion.inc>
TESTPROGRAM(test_smoke)
    block
        use metafor_ast, only: nodes, node_count, N_TYPEDEF
        use metafor_parser, only: parse_source
        use test_smoke_helpers, only: count_decls

        character(*), parameter :: LF = achar(10)
        character(:), allocatable :: src
        integer :: root, i, ntypes, ncomps

        src = 'module shapes' // LF // &
                '    implicit none' // LF // &
                '    type :: circle' // LF // &
                '        real :: radius = 1.0' // LF // &
                '        integer :: id' // LF // &
                '    end type circle' // LF // &
                'end module shapes' // LF // &
                'program main' // LF // &
                '    use shapes' // LF // &
                'end program main' // LF

        root = parse_source(src)

        ntypes = 0
        ncomps = 0
        do i = 1, node_count()
            if (nodes(i)%kind /= N_TYPEDEF) cycle
            if (.not. allocated(nodes(i)%name)) cycle
            if (nodes(i)%name /= 'circle') cycle
            ntypes = ntypes + 1
            ncomps = count_decls(i)
        end do

        TEST('smoke: a module with a derived type')
            ASSERT_GT(root, 0)          ! parse_source returns a root node
            ASSERT_EQ(ntypes, 1)        ! one derived type "circle" found
            ASSERT_EQ(ncomps, 2)        ! type "circle" has 2 component declarations
        END_TEST
    end block
END_TESTPROGRAM

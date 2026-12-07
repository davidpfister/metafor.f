! Executable statements that the specification-only parser must skip: the
! declarations around them must still be found.
module spec_only
    implicit none

contains

    subroutine busy(a, n, total)
        integer, intent(in) :: n
        real, intent(inout) :: a(n)
        real, intent(out) :: total
        integer :: i, end, contains
        real :: tmp

        end = 1
        contains = 2
        total = 0
        do concurrent (i = 1:n, a(i) > 0)
            a(i) = sqrt(a(i))
        end do
        outer: block
            type :: local_t
                integer :: k
            contains
                procedure, nopass :: hello
            end type local_t
            interface
                subroutine ext(x)
                    real, intent(in) :: x
                end subroutine ext
            end interface
            type(local_t) :: v
            v%k = 1
        end block outer
        critical
            total = total + 1
        end critical
        associate (s => a(1:n))
            total = sum(s)
        end associate
        select case (n)
        case (1:)
            total = total*2
        end select
        if (total > 0) goto 100
        print '(a, z8)', 'hex', n
100     continue
        tmp = merge(1.0, 2.0, total > 0) + .5e0_8
    contains
        subroutine inner(z)
            real, intent(in) :: z
            print *, z
        end subroutine inner
    end subroutine busy

    subroutine hello()
        print *, 'hello'
    end

    function counted(x) result(r)
        real, intent(in) :: x
        real :: r
        integer, save :: calls = 0
        calls = calls + 1
        r = x
        return
    end function counted

end module spec_only

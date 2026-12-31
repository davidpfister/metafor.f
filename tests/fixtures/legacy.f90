! Legacy and extension forms the front end tolerates.
module legacy
    implicit none

    type :: $record
        integer :: $count = 0
    end type $record

    ! labels on the statements of a type definition
10  type :: labeled_t
20      real :: x
30  end type

    ! old-style initialization and the exponent letter Q (GNU extensions)
    integer n /1/, m(3) /2*0, 1/
    real(16) quad /1.5q0/

contains

    subroutine report(x)
        real, intent(in) :: x
        write (*, 100) x
100     format(/9h value = , f10.3, &
               12h (units: m) , 'done')
200     format (1x, 'a "quoted" text; with ! inside', i5)
        print *, __LINE__ ? x
        print *, "an & ! inside a string, &
                 &continued"
    contains
        include 'legacy_inner.inc'
    end subroutine report

    include 'legacy_more.inc'

end module legacy

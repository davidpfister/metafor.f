! Legacy and extension forms the front end tolerates.
module legacy
    implicit none

    type :: $record
        integer :: $count = 0
    end type $record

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

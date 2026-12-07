module test_procedures

contains

    subroutine sub1(a, b)
        integer, intent(in) :: a
        real, intent(out), optional :: b
    end subroutine

    function func1(x, y) result(res)
        real, intent(in) :: x
        real, intent(in) :: y
        real :: res
    end function

    subroutine array_proc(arr)
        real, intent(inout) :: arr(:, :)
    end subroutine

end module

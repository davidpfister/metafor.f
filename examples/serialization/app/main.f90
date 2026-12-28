!> A library_t written to JSON and XML, read back into empty objects, and
!> written again: the texts must be the same. Then a few errors.
program serialization
    use library, only: library_t, person_t, dp, i8
    use json_serializer, only: to_json, from_json
    use xml_serializer, only: to_xml, from_xml
    implicit none

    type(library_t), target :: lib, from_j, from_x, bad
    character(:), allocatable :: json, xml, msg
    integer :: stat
    logical :: ok

    lib%name = 'City "Central" library & archive'
    lib%visitors = 12345678901_i8
    lib%books(1)%title = 'Modern Fortran Explained'
    lib%books(1)%isbn = '9780198811893'
    lib%books(1)%author%name = 'Michael Metcalf'
    lib%books(1)%author%born = 1933
    lib%books(1)%year = 2018
    lib%books(1)%price = 59.99_dp
    lib%books(1)%ratings = [4.5, 5.0, 4.75]
    lib%books(1)%chapters = [1, 2, 3, 5, 8]
    allocate(character(11) :: lib%books(1)%subjects(2))     ! LFortran 0.71 cannot do it by assignment
    lib%books(1)%subjects(1) = 'Fortran'
    lib%books(1)%subjects(2) = 'programming'
    lib%books(2)%title = 'Numerical Recipes <in Fortran 90>'
    lib%books(2)%isbn = '9780521574396'
    lib%books(2)%author%name = 'William H. Press'
    lib%books(2)%author%born = 1948
    lib%books(2)%year = 1996
    lib%books(2)%price = 0.1_dp
    lib%books(2)%available = .false.
    lib%books(2)%ratings = [3.0, 4.0, 3.5]
    ! books(2)%chapters stays unallocated: null in JSON, left out of XML
    lib%director = person_t('Ada Lovelace', 1815)
    lib%staff = [person_t('Grace Hopper', 1906), person_t('John Backus', 1924), &
            person_t('Frances Allen', 1932)]

    ok = .true.

    ! ---- JSON ----------------------------------------------------------------
    json = to_json(lib)
    print '(a)', '--- to_json(lib)'
    write(*, '(a)', advance='no') json
    call from_json(json, from_j, stat, msg)
    call check('from_json', stat == 0, msg)
    call check('JSON round trip', to_json(from_j) == json, 'texts differ')
    call check('chapters stay unallocated', .not. allocated(from_j%books(2)%chapters), '')
    ! from_j%director and from_j%staff were not allocated: made with create()
    call check('director created', allocated(from_j%director), 'not allocated')
    call check('staff created', allocated(from_j%staff), 'not allocated')
    if (allocated(from_j%staff)) call check('staff of 3', size(from_j%staff) == 3, 'wrong size')

    ! ---- XML -----------------------------------------------------------------
    xml = to_xml(lib)
    print '(/,a)', '--- to_xml(lib)'
    write(*, '(a)', advance='no') xml
    call from_xml(xml, from_x, stat, msg)
    call check('from_xml', stat == 0, msg)
    call check('XML round trip', to_xml(from_x) == xml, 'texts differ')
    call check('JSON and XML agree', to_json(from_x) == json, 'texts differ')

    ! ---- partial input and errors --------------------------------------------
    print '(/,a)', '--- partial input and errors'
    call from_json('{"name": "Annex", "books": [{"year": 2001}, {}]}', bad, stat, msg)
    call check('partial JSON', stat == 0 .and. bad%name == 'Annex' .and. bad%books(1)%year == 2001, msg)
    ! an allocatable array is resized to the document
    call from_json('{"staff": [{"name": "Alan Turing"}]}', from_j, stat, msg)
    call check('staff resized', stat == 0 .and. size(from_j%staff) == 1, msg)
    if (stat == 0) call check('new element filled', from_j%staff(1)%name == 'Alan Turing' .and. &
            from_j%staff(1)%born == 0, 'wrong values')
    call from_json('{"name": "x", "visitors": "many"}', bad, stat, msg)
    call report('wrong type', stat, msg)
    call from_json('{"books": [{}]}', bad, stat, msg)
    call report('wrong length', stat, msg)
    call from_json('{"name": "x",' // new_line('a') // '  "year" 2001}', bad, stat, msg)
    call report('bad JSON', stat, msg)
    call from_xml('<library_t><name>x</nom></library_t>', bad, stat, msg)
    call report('bad XML', stat, msg)

    if (.not. ok) error stop 1

contains

    subroutine check(what, cond, why)
        character(*), intent(in) :: what, why
        logical, intent(in)      :: cond

        if (cond) then
            print '(a)', '[ok]     ' // what
        else
            print '(a)', '[FAILED] ' // what // ': ' // why
            ok = .false.
        end if
    end subroutine

    !> An error that must be reported.
    subroutine report(what, st, why)
        character(*), intent(in) :: what, why
        integer, intent(in)      :: st

        if (st /= 0) then
            print '(a,i0,a)', '[ok]     ' // what // ': stat=', st, ', ' // why
        else
            print '(a)', '[FAILED] ' // what // ': no error'
            ok = .false.
        end if
    end subroutine

end program

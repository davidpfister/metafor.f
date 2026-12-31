!> Serialization tests: metafor_json, metafor_xml and metafor_yaml (from the
!> dependency) on the types of src/user/records.f90.
module test_serial_helpers
    use, intrinsic :: iso_fortran_env, only: int8, int16, int64, real32, real64
    use records, only: tag, record
    implicit none
    private
    public :: filled, same

contains

    !> A record with every component set.
    function filled() result(r)
        type(record) :: r

        r%tiny = -8_int8
        r%small = 1600_int16
        r%plain = 42
        r%big = 12345678901_int64
        r%single = 0.1_real32
        r%double = 59.99_real64
        r%flag = .true.
        r%code = 'AB-12'
        r%note = 'quotes " and \, <tags> & a # sign: kept'
        r%fixed = [1, 2, 3]
        r%values = [0.5_real64, -1.25_real64, 1.0e20_real64]
        r%switches = [.true., .false.]
        allocate(character(5) :: r%words(3))
        r%words(1) = 'alpha'
        r%words(2) = 'true'
        r%words(3) = '- x'
        r%main = tag('main', 1)
        r%extra = tag('', 2)
        r%pair(1) = tag('left', 3)
        r%pair(2) = tag('right', 4)
        r%tags = [tag('a', 5), tag('b', 6)]
        r%grid = 7
    end function

    !> Whether b holds what filled() put in a record (grid and link aside).
    logical function same(b) result(ok)
        type(record), intent(in) :: b

        ok = b%tiny == -8_int8 .and. b%small == 1600_int16 .and. b%plain == 42 .and. b%big == 12345678901_int64
        ok = ok .and. b%single == 0.1_real32 .and. b%double == 59.99_real64 .and. b%flag
        ok = ok .and. b%code == 'AB-12' .and. all(b%fixed == [1, 2, 3])
        ok = ok .and. allocated(b%note) .and. allocated(b%values) .and. allocated(b%switches) .and. allocated(b%words)
        if (.not. ok) return
        ok = b%note == 'quotes " and \, <tags> & a # sign: kept'
        ok = ok .and. size(b%values) == 3 .and. size(b%switches) == 2 .and. size(b%words) == 3
        if (.not. ok) return
        ok = b%values(1) == 0.5_real64 .and. b%values(2) == -1.25_real64 .and. b%values(3) == 1.0e20_real64
        ok = ok .and. b%switches(1) .and. .not. b%switches(2)
        ok = ok .and. b%words(1) == 'alpha' .and. b%words(2) == 'true' .and. b%words(3) == '- x'
        ok = ok .and. b%main%label == 'main' .and. b%main%weight == 1
        ok = ok .and. allocated(b%extra) .and. b%pair(2)%label == 'right' .and. b%pair(2)%weight == 4
        ok = ok .and. allocated(b%tags)
        if (.not. ok) return
        ok = b%extra%label == '' .and. b%extra%weight == 2 .and. size(b%tags) == 2
        if (.not. ok) return
        ok = b%tags(2)%label == 'b' .and. b%tags(2)%weight == 6
    end function

end module

#include <assertion.inc>
TESTPROGRAM(test_serial)
    block
        use metafor_json
        use metafor_xml
        use metafor_yaml
        use records
        use test_serial_helpers

        character(*), parameter :: NL = new_line('a')

        TEST('json round trip')
            type(record), target :: r, back
            character(:), allocatable :: text, msg
            integer :: stat
            r = filled()
            text = to_json(r)
            call from_json(text, back, stat, msg)
            EXPECT_EQ(stat, JSON_OK)
            EXPECT_TRUE(same(back))
            EXPECT_STREQ(to_json(back), text)
            ! skipped: the pointer and the rank-2 array
            EXPECT_EQ(index(text, '"link"'), 0)
            EXPECT_EQ(index(text, '"grid"'), 0)
            EXPECT_TRUE(all(back%grid == 0))
        END_TEST

        TEST('xml round trip')
            type(record), target :: r, back
            character(:), allocatable :: text, msg
            integer :: stat
            r = filled()
            text = to_xml(r)
            call from_xml(text, back, stat, msg)
            EXPECT_EQ(stat, XML_OK)
            EXPECT_TRUE(same(back))
            EXPECT_STREQ(to_xml(back), text)
            EXPECT_GT(index(text, '<record>'), 0)
            EXPECT_GT(index(to_xml(r, 'entry'), '<entry>'), 0)
        END_TEST

        TEST('yaml round trip')
            type(record), target :: r, back
            character(:), allocatable :: text, msg
            integer :: stat
            r = filled()
            text = to_yaml(r)
            call from_yaml(text, back, stat, msg)
            EXPECT_EQ(stat, YAML_OK)
            EXPECT_TRUE(same(back))
            EXPECT_STREQ(to_yaml(back), text)
            ! strings that would read as something else are quoted (the
            ! elements of words have length 5: their blanks are kept)
            EXPECT_GT(index(text, 'words: [alpha, "true ", "- x  "]'), 0)
            EXPECT_GT(index(text, 'code: "AB-12"') + index(text, 'code: AB-12'), 0)
        END_TEST

        TEST('formats agree')
            type(record), target :: r, from_x, from_y
            character(:), allocatable :: msg
            integer :: stat
            r = filled()
            call from_xml(to_xml(r), from_x, stat, msg)
            call from_yaml(to_yaml(r), from_y, stat, msg)
            EXPECT_STREQ(to_json(from_x), to_json(r))
            EXPECT_STREQ(to_json(from_y), to_json(r))
        END_TEST

        TEST('unallocated and partial')
            type(record), target :: r, back
            character(:), allocatable :: msg
            integer :: stat
            ! unallocated components: null in JSON and YAML, left out of XML
            EXPECT_GT(index(to_json(r), '"note": null'), 0)
            EXPECT_GT(index(to_yaml(r), 'note: null'), 0)
            EXPECT_EQ(index(to_xml(r), '<note>'), 0)
            ! a component the text leaves out, or gives as null, keeps its value
            back%plain = 5
            back%code = 'kept'
            call from_json('{"tiny": 1, "code": null}', back, stat, msg)
            EXPECT_EQ(stat, JSON_OK)
            EXPECT_EQ(back%plain, 5)
            EXPECT_STREQ(back%code, 'kept')
            call from_yaml('small: 2' // NL // 'code: ~' // NL, back, stat, msg)
            EXPECT_EQ(stat, YAML_OK)
            EXPECT_EQ(int(back%small), 2)
            EXPECT_STREQ(back%code, 'kept')
            call from_xml('<r><big>3</big></r>', back, stat, msg)
            EXPECT_EQ(stat, XML_OK)
            EXPECT_TRUE(back%big == 3)
            EXPECT_EQ(int(back%tiny), 1)
            ! an allocatable array of objects is resized, new objects created
            call from_json('{"tags": [{"label": "x"}, {}, {"weight": 9}]}', back, stat, msg)
            EXPECT_EQ(stat, JSON_OK)
            EXPECT_EQ(size(back%tags), 3)
            EXPECT_EQ(back%tags(3)%weight, 9)
            ! an unallocated scalar object is created
            EXPECT_FALSE(allocated(r%extra))
            call from_yaml('extra:' // NL // '  weight: 4' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_OK)
            EXPECT_TRUE(allocated(r%extra))
            if (allocated(r%extra)) then
                EXPECT_EQ(r%extra%weight, 4)
            end if
        END_TEST

        TEST('errors')
            type(record), target :: r
            real, target :: not_reflected
            character(:), allocatable :: msg
            integer :: stat
            ! syntax: the object is left as it was
            r%plain = 1
            call from_json('{"plain": 2, "tiny" 3}', r, stat, msg)
            EXPECT_EQ(stat, JSON_SYNTAX)
            EXPECT_EQ(r%plain, 1)
            call from_json('[1, 2]', r, stat, msg)
            EXPECT_EQ(stat, JSON_SYNTAX)
            call from_xml('<r><plain>2</plain>', r, stat, msg)
            EXPECT_EQ(stat, XML_SYNTAX)
            call from_yaml('plain: 2' // NL // '  tiny: 3' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_SYNTAX)
            EXPECT_EQ(r%plain, 1)
            call from_yaml('- 1' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_SYNTAX)
            ! a value that does not fit, with the component in the message
            call from_json('{"plain": "many"}', r, stat, msg)
            EXPECT_EQ(stat, JSON_MISMATCH)
            EXPECT_STREQ(msg, 'record%plain: not an integer: "many"')
            call from_xml('<r><main><weight>x</weight></main></r>', r, stat, msg)
            EXPECT_EQ(stat, XML_MISMATCH)
            EXPECT_STREQ(msg, 'record%main: tag%weight: not an integer: "x"')
            call from_yaml('pair:' // NL // '  - label: one' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_MISMATCH)
            EXPECT_STREQ(msg, 'record%pair: expected 2 elements, got 1')
            call from_json('{"main": 3}', r, stat, msg)
            EXPECT_EQ(stat, JSON_MISMATCH)
            ! an object of a type that is not reflected
            EXPECT_STREQ(to_json(not_reflected), '')
            call from_json('{}', not_reflected, stat, msg)
            EXPECT_EQ(stat, JSON_UNSUPPORTED)
            call from_yaml('a: 1' // NL, not_reflected, stat, msg)
            EXPECT_EQ(stat, YAML_UNSUPPORTED)
        END_TEST

        TEST('xml input')
            type(record), target :: r
            character(:), allocatable :: msg
            integer :: stat
            call from_xml('<?xml version="1.0"?>' // NL // '<!-- a comment -->' // NL // &
                    '<record kind="test"><note><![CDATA[a <b> c]]> &amp; &#65;</note>' // &
                    '<WORDS><item>x</item><item>yy</item></WORDS><unknown><x/></unknown></record>', r, stat, msg)
            EXPECT_EQ(stat, XML_OK)
            EXPECT_STREQ(r%note, 'a <b> c & A')
            EXPECT_EQ(size(r%words), 2)
            EXPECT_STREQ(r%words(2), 'yy')
        END_TEST

        TEST('yaml input')
            type(record), target :: r
            character(:), allocatable :: msg
            integer :: stat
            call from_yaml('---' // NL // &
                    '# a record' // NL // &
                    '"plain": 7        # a quoted key' // NL // &
                    "note: 'it''s # not a comment'" // NL // &
                    'flag: True' // NL // &
                    'values:' // NL // &
                    '- 1.5' // NL // &
                    '-   2' // NL // &
                    'words: ["a, b", c]' // NL // &
                    'tags:' // NL // &
                    '  - label: first' // NL // &
                    '    weight: 1' // NL // &
                    '  -' // NL // &
                    '    label: second' // NL // &
                    '  - {}' // NL // &
                    'unknown:' // NL // &
                    '  deep: [1, 2]' // NL // &
                    '...' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_OK)
            EXPECT_STREQ(msg, '')
            EXPECT_EQ(r%plain, 7)
            EXPECT_STREQ(r%note, "it's # not a comment")
            EXPECT_TRUE(r%flag)
            EXPECT_EQ(size(r%values), 2)
            EXPECT_EQ(size(r%words), 2)
            EXPECT_STREQ(r%words(1), 'a, b')
            EXPECT_EQ(size(r%tags), 3)
            EXPECT_STREQ(r%tags(2)%label, 'second')
            ! what the reader does not take
            call from_yaml('note: |' // NL // '  text' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_SYNTAX)
            call from_yaml('main: &anchor {}' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_SYNTAX)
            call from_yaml('main: {label: x}' // NL, r, stat, msg)
            EXPECT_EQ(stat, YAML_SYNTAX)
        END_TEST
    end block
END_TESTPROGRAM

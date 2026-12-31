!> Code generator tests.
!>  - Golden files: the reflection code of tests/runtime/src/user is compared
!>    with tests/runtime/src/generated (which the runtime tests compile and
!>    run). Run with --update to rewrite it after a deliberate change:
!>        fpm test generator -- --update
!>  - Names: type ids, FNV-1a, glob patterns.
!>  - Which types are reflected, how kinds are imported, which bindings are
!>    callable (tests/fixtures/generator/kinds.f90).
module test_generator_helpers
    implicit none
    private
    public :: has

contains

    !> Whether text contains piece (printed when it does not).
    logical function has(text, piece)
        character(*), intent(in) :: text, piece

        has = index(text, piece) > 0
        if (.not. has) print '(4x,a)', 'missing: ' // piece
    end function

end module

#include <assertion.inc>
TESTPROGRAM(test_generator)
    block
        use metafor_base, only: recover
        use metafor_parser, only: spec_only
        use metafor_model
        use metafor_generator
        use test_support, only: matches_golden, &
                load_model
        use test_generator_helpers, only: has
#ifdef _FPM
        character(*), parameter :: USER = 'tests/runtime/src/user/', OUT = 'tests/runtime/src/generated/'
#else
        character(*), parameter :: USER = '../runtime/src/user/', OUT = '../runtime/src/generated/'
#endif
        logical :: update
        integer :: i
        character(256) :: arg
        type(model) :: m, k
        type(name_entry), allocatable :: none(:), changed(:)
        integer, allocatable :: ids(:)
        character(40), allocatable :: sources(:)
        character(:), allocatable :: text, msg, path
        integer :: stat, t

        update = .false.
        do i = 1, command_argument_count()
            call get_command_argument(i, arg)
            if (arg == '--update') update = .true.
        end do
        recover = .true.
        spec_only = .true.
        allocate(none(0))

        TEST('names')
            ASSERT_EQ(fnv1a32(''), int(z'811c9dc5', kind(fnv1a32(''))))
            ASSERT_EQ(fnv1a32('a'), int(z'e40c292c', kind(fnv1a32(''))))
            ASSERT_EQ(fnv1a32('foobar'), int(z'bf9cf968', kind(fnv1a32(''))))
            ASSERT_STREQ(type_id('shapes', 'circle_t'), 'shapes__circle_t')          ! short names
            ! hashed when long, and mf_make_<id> fits in 63 characters
            text = type_id('long_names', 'a_derived_type_whose_name_takes_all_sixty_three_characters_okay')
            ASSERT_STREQ(text, 'long_names__a_derived_type_whose_name_takes__41a47e9f')
            ASSERT_LE(len('mf_make_' // text), 63)
            ASSERT_TRUE(glob_match('shapes::*', 'shapes::circle_t'))
            ASSERT_TRUE(glob_match('*::?ing_t', 'shapes::ring_t'))
            ASSERT_FALSE(glob_match('shapes::c*', 'shapes::ring_t'))
            ASSERT_TRUE(glob_match('*', ''))                                      ! * matches nothing
        END_TEST

        TEST('golden: tests/runtime/src/generated')
            sources = [character(40) :: USER // 'basic_types.f90', USER // 'long_names.f90', USER // 'records.f90', &
                    USER // 'shapes.f90', USER // 'strings.f90']
            ASSERT_TRUE(load_model(m, sources))
            ids = reflected_types(m, none, none)
            ASSERT_EQ(size(ids), 16)                                              ! reflected types
            do i = 1, size(ids)
                t = ids(i)
                path = OUT // type_id(m%modules(m%types(t)%module)%name, m%types(t)%name) // '.f90'
                ASSERT_TRUE(matches_golden(render_type(m, t), path, update))
            end do
            ASSERT_TRUE(matches_golden(render_registry(m, ids), OUT // 'registry.f90', update))
            ! generate --check: the runtime sources are up to date
            call generate(m, OUT, none, none, .true., changed, stat, msg)
            ASSERT_EQ(stat, 0)
            ASSERT_EQ(size(changed), 0)
        END_TEST

        TEST('selection')
            ids = reflected_types(m, [name_entry('shapes::*')], none)
            ASSERT_EQ(size(ids), 3)                                               ! include shapes::*
            ids = reflected_types(m, [name_entry('shapes')], [name_entry('*::ring_t')])
            ASSERT_EQ(size(ids), 2)                                               ! include a module, exclude a type
            ids = reflected_types(m, none, [name_entry('test_basic_types')])
            ASSERT_EQ(size(ids), 7)                                               ! exclude a module
        END_TEST

        TEST('kinds and callability')
#ifdef _FPM
            ASSERT_TRUE(load_model(k, ['tests/fixtures/generator/kinds.f90']))
#else
            ASSERT_TRUE(load_model(k, ['../fixtures/generator/kinds.f90']))
#endif
            ids = reflected_types(k, none, none)
            ASSERT_EQ(size(ids), 2)                                               ! holder_t and alias_t (not the PDT)
            t = k%find_type('gen_kinds', 'holder_t')
            text = render_type(k, t)
            ! a public kind is imported from its module
            ASSERT_TRUE(has(text, 'use gen_kinds, only: mf_t => holder_t, mf_k_rk => rk'))
            ! a kind from an intrinsic module
            ASSERT_TRUE(has(text, 'use, intrinsic :: iso_fortran_env, only: mf_k_int32 => int32'))
            ! set_x is callable; set_n (private kind) is not
            ASSERT_TRUE(has(text, "binding_info('set_x', BINDING_SUBROUTINE, .true., .false., 1, 1)"))
            ASSERT_TRUE(has(text, "binding_info('set_n', BINDING_SUBROUTINE, .false., .false., 1, 1)"))
            ! make (NOPASS) is callable
            ASSERT_TRUE(has(text, "binding_info('make', BINDING_FUNCTION, .true., .false., 1, 1)"))
            ASSERT_TRUE(has(text, 'allocate (res%scalar, source=x%make(a1))'))
            ! operator(+) is listed, not callable
            ASSERT_TRUE(has(text, "binding_info('operator(+)', BINDING_FUNCTION, .false., .true."))
            ! bump takes the reflected type
            ASSERT_TRUE(has(text, 'type is (mf_t)'))
            ! resize (ALLOCATABLE, INTENT(INOUT)) is not callable
            ASSERT_TRUE(has(text, "binding_info('resize', BINDING_SUBROUTINE, .false., .false., 1, 1)"))
            ! a private binding is not listed
            ASSERT_EQ(index(text, "'secret'"), 0)
            ! a pointer component is not settable; an unlimited polymorphic component
            ! (type_module: the module of a derived type, '' for CLASS(*))
            ASSERT_TRUE(has(text, "'holder_t', 'gen_kinds', '', &"))
            ASSERT_TRUE(has(text, "'*', '', '', &"))
            ! the pointer component has no setter
            ASSERT_EQ(index(text, 'case (3)' // new_line('a') // '                select rank'), 0)
        END_TEST
    end block
END_TESTPROGRAM

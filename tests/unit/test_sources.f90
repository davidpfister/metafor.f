!> Tests of source collection (metafor_sources): files, folders and fpm.toml
!> manifests as inputs. Run from the project's root, as fpm test does.
module test_sources_helpers
    use metafor_sources, only: path_list_t
    implicit none
    private
    public :: position, any_ending, any_containing

contains

    !> The position of path in files; huge(1) if absent.
    integer function position(files, path) result(k)
        type(path_list_t), intent(in) :: files
        character(*), intent(in)      :: path

        do k = 1, files%n
            if (files%get(k) == path) return
        end do
        k = huge(k)
    end function

    logical function any_ending(files, suffix) result(yes)
        type(path_list_t), intent(in) :: files
        character(*), intent(in)      :: suffix
        !private
        character(:), allocatable :: f
        integer :: k, n

        yes = .false.
        do k = 1, files%n
            f = files%get(k)
            n = len(f)
            if (n >= len(suffix)) yes = yes .or. f(n - len(suffix) + 1:) == suffix
        end do
    end function

    logical function any_containing(files, part) result(yes)
        type(path_list_t), intent(in) :: files
        character(*), intent(in)      :: part
        !private
        integer :: k

        yes = .false.
        do k = 1, files%n
            yes = yes .or. index(files%get(k), part) > 0
        end do
    end function

end module

#include <assertion.inc>
TESTPROGRAM(test_sources)
    block
        use metafor_sources, only: path_list_t, &
                collect_sources, &
                is_fortran_source, &
                fpm_source_dirs
        use test_sources_helpers, only: position, &
                any_ending, &
                any_containing

        type(path_list_t) :: files, dirs
        integer :: stat, n, u
        character(:), allocatable :: msg
        logical :: ok
#ifdef _FPM
        character(*), parameter :: manifest = 'build/metafor_manifest_test.toml'
#else
        character(*), parameter :: manifest = '../../build/metafor_manifest_test.toml'
#endif
        TEST('extensions')
            ! free-form sources, either case
            ok = is_fortran_source('a.f90') .and. is_fortran_source('b.F90') .and. is_fortran_source('c.f08') &
                    .and. is_fortran_source('dir.x/d.F23')
            ASSERT_TRUE(ok)
            ! fixed form and other files are left out
            ok = is_fortran_source('a.f') .or. is_fortran_source('a.for') .or. is_fortran_source('a.ast') &
                    .or. is_fortran_source('f90')
            ASSERT_FALSE(ok)
        END_TEST

        TEST('folder')
            files = path_list_t()
#ifdef _FPM
            call collect_sources('tests/fixtures', files, stat, msg)
            ASSERT_EQ(stat, 0)                                          ! tests/fixtures is read
            ASSERT_TRUE(files%has('tests/fixtures/oop.f90'))            ! sources found
            ASSERT_TRUE(files%has('tests/fixtures/model/geo_api.f90'))  ! subfolders included
            ASSERT_FALSE(any_ending(files, '.ast'))                     ! golden files are not sources
            ASSERT_FALSE(any_ending(files, '.model'))
            ! sorted by name
            ASSERT_LT(position(files, 'tests/fixtures/attributes.f90'), position(files, 'tests/fixtures/basic_types.f90'))
#else
            call collect_sources('../fixtures', files, stat, msg)
            ASSERT_EQ(stat, 0)                                          ! tests/fixtures is read
            ASSERT_TRUE(files%has('../fixtures/oop.f90'))            ! sources found
            ASSERT_TRUE(files%has('../fixtures/model/geo_api.f90'))  ! subfolders included
            ASSERT_FALSE(any_ending(files, '.ast'))                     ! golden files are not sources
            ASSERT_FALSE(any_ending(files, '.model'))
            ! sorted by name
            ASSERT_LT(position(files, '../fixtures/attributes.f90'), position(files, '../fixtures/basic_types.f90'))
#endif
        END_TEST

        TEST('fpm.toml')
            files = path_list_t()
#ifdef _FPM
            call collect_sources('fpm.toml', files, stat, msg)
#else
            call collect_sources('../../fpm.toml', files, stat, msg)
#endif
            ASSERT_EQ(stat, 0)                                          ! the manifest is read
            ! library, executable and test sources (source-dir of each)
#ifdef _FPM
            ASSERT_TRUE(files%has('src/metafor_parser.f90'))
            ASSERT_TRUE(files%has('app/metafor_ast_cli.f90'))
            ASSERT_TRUE(files%has('tests/unit/test_sources.f90'))
            ! only the package's source folders
            ASSERT_FALSE(any_containing(files, 'build/'))
            ASSERT_FALSE(any_containing(files, 'tests/fixtures/'))
#else
            ASSERT_TRUE(files%has('../../src/metafor_parser.f90'))
            ASSERT_TRUE(files%has('../../app/metafor_ast_cli.f90'))
            ASSERT_TRUE(files%has('../../tests/unit/test_sources.f90'))
            ! only the package's source folders
            ASSERT_FALSE(any_containing(files, '../../build/'))
            ASSERT_FALSE(any_containing(files, '../../tests/fixtures/'))
#endif
        END_TEST

        ! A manifest written for the test: comments, quoting, target tables,
        ! folders relative to the manifest, missing folders left out.
        TEST('manifest parsing')
            open(newunit=u, file=manifest, status='replace', action='write')
            write(u, '(a)') 'name = "pkg"   # [library] in a comment'
            write(u, '(a)') '[library]'
            write(u, '(a)') 'source-dir = "../src"  # the library'
            write(u, '(a)') '[[executable]]'
            write(u, '(a)') 'name = "tool"'
            write(u, '(a)') "source-dir = '../tests/fixtures/model'"
            write(u, '(a)') '[[test]]'
            write(u, '(a)') 'source-dir = "missing_folder"'
            close(u)
            call fpm_source_dirs(manifest, dirs, stat, msg)
            ASSERT_EQ(stat, 0)
            ASSERT_EQ(dirs%n, 2)                                        ! two existing source folders
            if (dirs%n == 2) then
                ! folders relative to the manifest, in order
#ifdef _FPM
                ASSERT_STREQ(dirs%get(1), 'build/../src')
                ASSERT_STREQ(dirs%get(2), 'build/../tests/fixtures/model')
#else
                ASSERT_STREQ(dirs%get(1), '../../build/../src')
                ASSERT_STREQ(dirs%get(2), '../../build/../tests/fixtures/model')
#endif
            end if
            open(newunit=u, file=manifest, status='old')
            close(u, status='delete')
        END_TEST

        TEST('files and errors')
            files = path_list_t()
#ifdef _FPM
            call collect_sources('tests/fixtures/oop.f90', files, stat, msg)
            ASSERT_EQ(stat, 0)                                          ! a file input is taken as it is
            ASSERT_EQ(files%n, 1)
            call collect_sources('tests/fixtures', files, stat, msg)
            n = files%n
            call collect_sources('tests/fixtures/oop.f90', files, stat, msg)
#else
            call collect_sources('../../tests/fixtures/oop.f90', files, stat, msg)
            ASSERT_EQ(stat, 0)                                          ! a file input is taken as it is
            ASSERT_EQ(files%n, 1)
            call collect_sources('../../tests/fixtures', files, stat, msg)
            n = files%n
            call collect_sources('../../tests/fixtures/oop.f90', files, stat, msg)
#endif
            ASSERT_EQ(files%n, n)                                       ! a file named twice is listed once
            call collect_sources('no/such/path.f90', files, stat, msg)
            ASSERT_NE(stat, 0)                                          ! a missing input is reported
            ASSERT_STRNE(msg, '')
            ASSERT_EQ(files%n, n)
            call collect_sources('no/such/fpm.toml', files, stat, msg)
            ASSERT_NE(stat, 0)                                          ! a missing manifest is reported
        END_TEST
    end block
END_TESTPROGRAM

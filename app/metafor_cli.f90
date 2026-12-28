!> metafor: generate the reflection code of Fortran sources for the metafor
!> runtime library.
!>
!>   metafor [options] input ...
!>
!> Each input is a source file, a folder (its free-form sources, searched
!> recursively, skipping hidden folders and build/), or an fpm.toml (the
!> sources of the package's library, executables, tests and examples).
!> The public types of their modules are reflected: one submodule per type,
!> <module>__<type>.f90, and registry.f90, written to the output folder.
!> A file is written only when its contents change, and generated files the
!> output no longer holds are removed.
!>
!>   -o, --output DIR     the output folder (default: generated)
!>   --include PATTERN    reflect only the types matching a pattern (can be
!>                        repeated); 'module::type' with '*' and '?', or a
!>                        module name pattern
!>   --exclude PATTERN    do not reflect the types matching the pattern
!>   --check              write nothing; list the files that would change,
!>                        and exit with status 1 when some would
!>   --list               list the types that would be reflected, and stop
!>   --quiet              print only errors
!>
!> The exit status is 1 when an input is missing, a file fails to parse or
!> the output cannot be written (or, with --check, is out of date).
! app.inc defines the module applibrary: each program gives it its own name,
! or fpm, building the programs in parallel, writes one applibrary.mod twice.
#define applibrary metafor_cli_app
#include <app.inc>
console(metafor_cli)
    main(args)
        use metafor_base, only: recover, &
                diags, &
                n_diags, &
                clear_diags, &
                failing, &
                SEV_ERROR
        use metafor_parser, only: parse_file, &
                spec_only
        use metafor_model, only: model_t, &
                name_t, &
                append_name
        use metafor_model_builder, only: build_file, &
                resolve_model
        use metafor_sources, only: path_list_t, &
                collect_sources
        use metafor_generator, only: generate, &
                reflected_types

        character(:), allocatable :: arg, msg, file, outdir
        logical :: quiet, check, list_mode, bad_input
        type(model_t) :: model
        type(path_list_t) :: files
        type(name_t), allocatable :: include(:), exclude(:), changed(:)
        integer, allocatable :: ids(:)
        integer :: i, k, n, root, nfailed, stat

        recover = .true.
        spec_only = .true.
        quiet = .false.
        check = .false.
        list_mode = .false.
        bad_input = .false.
        outdir = 'generated'
        allocate(include(0), exclude(0))
        n = size(args)
        if (n == 0) then
            print '(a)', 'usage: metafor [-o DIR] [--include PATTERN] [--exclude PATTERN] [--check] [--list] [--quiet] ' // &
                    '(file | folder | fpm.toml) ...'
            stop
        end if

        i = 1
        do while (i <= n)
            arg = unquoted(args(i)%chars)
            select case (arg)
            case ('-o', '--output', '--include', '--exclude')
                if (i == n) then
                    write(*, '(a)') 'error: ' // arg // ' needs a value'
                    stop 1, quiet=.true.
                end if
                i = i + 1
                select case (arg)
                case ('--include')
                    call append_name(include, unquoted(args(i)%chars))
                case ('--exclude')
                    call append_name(exclude, unquoted(args(i)%chars))
                case default
                    outdir = unquoted(args(i)%chars)
                end select
            case ('--check')
                check = .true.
            case ('--list')
                list_mode = .true.
            case ('--quiet')
                quiet = .true.
            case default
                if (arg(1:min(1, len(arg))) == '-') then
                    write(*, '(a)') 'error: unknown option ' // arg
                    stop 1, quiet=.true.
                end if
                call collect_sources(arg, files, stat, msg)
                if (stat /= 0) then
                    write(*, '(a)') arg // ': error: ' // msg
                    bad_input = .true.
                end if
            end select
            i = i + 1
        end do

        nfailed = 0
        do k = 1, files%n
            file = files%get(k)
            call clear_diags()
            root = parse_file(file)
            do i = 1, n_diags
                write(*, '(a,":",i0,":",i0,": ",a,": ",a)') diags(i)%file, diags(i)%line, diags(i)%col, &
                        trim(merge('error  ', 'warning', diags(i)%severity == SEV_ERROR)), diags(i)%msg
            end do
            if (failing .or. root == 0) then
                nfailed = nfailed + 1
            else
                call build_file(model, root, file)
            end if
        end do
        if (nfailed > 0 .or. bad_input) then
            print '(i0,a,i0,a)', files%n - nfailed, ' of ', files%n, ' files parsed'
            stop 1, quiet=.true.
        end if
        call resolve_model(model)

        if (list_mode) then
            ids = reflected_types(model, include, exclude)
            do k = 1, size(ids)
                write(*, '(a)') model%qualified_name(ids(k))
            end do
            stop
        end if

        call generate(model, outdir, include, exclude, check, changed, stat, msg)
        if (stat /= 0) then
            write(*, '(a)') 'error: ' // msg
            stop 1, quiet=.true.
        end if
        if (check) then
            do k = 1, size(changed)
                if (changed(k)%s(1:1) == '-') then
                    write(*, '(a)') changed(k)%s(2:) // ': stale'
                else
                    write(*, '(a)') changed(k)%s // ': out of date'
                end if
            end do
            if (size(changed) > 0) stop 1, quiet=.true.
        else if (.not. quiet) then
            do k = 1, size(changed)
                if (changed(k)%s(1:1) == '-') then
                    write(*, '(a)') 'removed ' // changed(k)%s(2:)
                else
                    write(*, '(a)') 'wrote ' // changed(k)%s
                end if
            end do
            print '(i0,a,i0,a)', size(reflected_types(model, include, exclude)), ' types, ', size(changed), &
                    ' files changed'
        end if
    endmain
end

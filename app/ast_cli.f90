!> metafor-ast: parse Fortran sources with the metafor front end and print
!> their syntax trees or semantic model, or the diagnostics of the files that
!> fail.
!>
!>   metafor-ast [options] input ...
!>
!> Each input is a source file, a folder (its free-form sources, searched
!> recursively, skipping hidden folders and build/), or an fpm.toml (the
!> sources of the package's library, executables, tests and examples).
!>
!>   --quiet  print only diagnostics and a summary
!>   --full   parse executable statements too (default: specification only)
!>   --model  print the semantic model of all the files (names resolved
!>            across them) instead of the trees
!>   --list   print the files the inputs name, and stop
!>   --json   print the trees as JSON: an array with the tree of each file
!>            that parses
!>   --dot    print the derived types of all the files as a class diagram
!>            in the DOT language of Graphviz (dot -Tsvg)
!>   --mermaid  the same class diagram in Mermaid
!>
!> The exit status is 1 when an input is missing or a file fails to parse.
! app.inc defines the module applibrary: each program gives it its own name,
! or fpm, building the programs in parallel, writes one applibrary.mod twice.
#define applibrary metafor_ast_cli_app
#include <app.inc>
console(metafor_ast_cli)
    main(args)
        use metafor_base, only: recover, &
                diags, &
                n_diags, &
                clear_diags, &
                failing, &
                SEV_ERROR
        use metafor_parser, only: parse_file, &
                spec_only
        use metafor_ast_dump, only: dump_tree, &
                dump_json
        use metafor_model, only: model
        use metafor_model_builder, only: build_file, &
                resolve_model
        use metafor_model_dump, only: dump_model
        use metafor_model_diagram, only: dot_diagram, &
                mermaid_diagram
        use metafor_sources, only: path_list, &
                collect_sources
        use iso_fortran_env, only: output_unit, &
                error_unit

        character(:), allocatable :: arg, text, msg, file, output
        logical :: quiet, model_mode, list_mode, bad_input
        type(model) :: m
        type(path_list) :: files
        integer :: i, k, root, nfailed, stat, ntrees, log

        recover = .true.
        spec_only = .true.
        quiet = .false.
        model_mode = .false.
        list_mode = .false.
        bad_input = .false.
        output = 'text'
        if (size(args) == 0) then
            print '(a)', 'usage: metafor-ast [--quiet] [--full] [--model | --json | --dot | --mermaid] [--list] ' // &
                    '(file | folder | fpm.toml) ...'
            stop
        end if

        ! Options, and the files the inputs name.
        do i = 1, size(args)
            arg = unquoted(args(i)%chars)
            select case (arg)
            case ('--quiet')
                quiet = .true.
            case ('--full')
                spec_only = .false.
            case ('--model')
                model_mode = .true.
            case ('--json')
                output = 'json'
            case ('--dot', '--mermaid')
                model_mode = .true.
                output = arg(3:)
            case ('--list')
                list_mode = .true.
            case default
                call collect_sources(arg, files, stat, msg)
                if (stat /= 0) then
                    write(error_unit, '(a)') arg // ': error: ' // msg
                    bad_input = .true.
                end if
            end select
        end do

        if (list_mode) then
            do k = 1, files%n
                write(*, '(a)') files%get(k)
            end do
            if (bad_input) stop 1, quiet=.true.
            stop
        end if

        ! Diagnostics go to the standard error when the output is JSON or a
        ! diagram, which they would spoil.
        log = merge(output_unit, error_unit, output == 'text')
        nfailed = 0
        ntrees = 0
        if (output == 'json' .and. .not. quiet) write(*, '(a)', advance='no') '['
        do k = 1, files%n
            file = files%get(k)
            call clear_diags()
            root = parse_file(file)
            do i = 1, n_diags
                write(log, '(a,":",i0,":",i0,": ",a,": ",a)') diags(i)%file, diags(i)%line, diags(i)%col, &
                        trim(merge('error  ', 'warning', diags(i)%severity == SEV_ERROR)), diags(i)%msg
            end do
            if (failing .or. root == 0) then
                nfailed = nfailed + 1
            else if (model_mode) then
                call build_file(m, root, file)
            else if (.not. quiet) then
                text = ''
                if (output == 'json') then
                    call dump_json(root, text)
                    text = merge(',', ' ', ntrees > 0) // text(:len(text) - 1)
                    ntrees = ntrees + 1
                else
                    call dump_tree(root, text)
                end if
                write(*, '(a)', advance='no') text
            end if
        end do
        if (output == 'json' .and. .not. quiet) write(*, '(a)') ']'

        if (model_mode) call resolve_model(m)
        if (model_mode .and. .not. quiet) then
            text = ''
            select case (output)
            case ('dot'); call dot_diagram(m, text)
            case ('mermaid'); call mermaid_diagram(m, text)
            case default; call dump_model(m, text)
            end select
            write(*, '(a)', advance='no') text
        end if
        if (quiet .or. nfailed > 0) write(log, '(i0,a,i0,a)') files%n - nfailed, ' of ', files%n, ' files parsed'
        if (nfailed > 0 .or. bad_input) stop 1, quiet=.true.
    endmain
end

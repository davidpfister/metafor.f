<!--! @mainpage -->
<h1 class="title">
    <span class="name">METAFOR</span>
    <br>
    <span class="text">Compile-time reflection for Fortran</span>
    <br>
    <span class="tagline">
    Reflect on your Fortran code.
    </span>
</h1>
<br>

<div class="actions">
    <div class="action">
        <a class="button medium brand" href="index.html#autotoc_md2">Get Started</a>
    </div>
    <div class="action">
        <a class="button medium alt" href="topics.html">API</a>
    </div>
    <div class="action">
        <a class="button medium alt" href="https://github.com/davidpfister/metafor.f" target="_blank" rel="noreferrer">View on GitHub</a>
    </div>
</div>

# Introduction
<!-- ABOUT THE PROJECT -->
## About the Project
<center>
<p align="center">
  <img src="https://github.com/davidpfister/metafor.f/blob/master/.dox/images/cowboy.png?raw=true" width="300" height="300">
</p>
</center>

> **Status:** early work in progress. The front end, the semantic model, the
> runtime API, the generator that writes the reflection code and a simple
> fpm integration (response files) work.

Fortran has no reflection: a program cannot list the components of a derived
type, look one up by name, or generate code from a type's definition. metafor
adds this as a code-generation step:

1. Fortran sources are parsed by a front end derived from
   [sfort](https://github.com/Beliavsky/sfort) (`src/parser/`).
2. The syntax tree is turned into a semantic model: modules, derived types,
   components, type-bound procedures, visibility, inheritance.
3. From that model metafor generates Fortran code:
   - a reflection registry, implemented as submodules of the `metafor` module,
     with one submodule per derived type;
   - later, user code produced from templates (serializers, comparison,
     printing…), driven by a small DSL.

User code is never modified: generated submodules `use` the user's modules,
and user code `use`s `metafor`.

```fortran
use metafor

type(circle_t) :: c
type(value_ref) :: v
real(dp) :: x, y
class(*), allocatable :: a, pts(:), obj

print *, type_name(c)              ! "circle_t"
print *, field_names(c)            ! label, center, radius
v = get(c, "radius")               ! v%scalar points to c%radius

call set(c, "center", [1.0_dp, 2.0_dp])
call invoke(c, "grow")             ! a binding called by name
call invoke(c, "move", 1.0_dp, 2.0_dp)   ! with arguments of any type and rank
call invoke(c, "get_center", x, y)  ! outputs too
call evaluate(c, "area", a)        ! a function binding: a = c%area()
call evaluate(c, "center_copy", pts)   ! array results too
print *, extends_type(c, "shape_t")
call create("circle_t", obj)       ! an object made from a type name
call create("circle_t", obj, 2.0_dp)   ! through the custom constructor
...
```

(API of `src/metafor.f90`; subject to change.)

<!-- GETTING STARTED -->
## Installation

### Requirements

To build that library you need

- a Fortran 2008 compliant compiler, or better, a Fortran 2018 compliant compiler (gfortran, Intel Fortran, flang and LFortran are known to work for _metafor.f_).

The following compilers are tested on the default branch of _metafor.f_:

<center>

| Name |	Version	| Platform	| Architecture |
|:--:|:--:|:--:|:--:|
| GCC Fortran (MinGW) | 14 | Windows 10 | x86_64 |
| Intel oneAPI classic	| 2021.5	| Windows 10 |	x86_64 |
| Intel Fortran compiler	| 2024.2	| Windows 11 |	x86_64 |
| GCC Fortran | 13, 14, 16 | Ubuntu | x86_64 |
| Intel Fortran compiler	| 2026.3	| Ubuntu |	x86_64 |
| LLVM flang | 23.1 | Ubuntu | x86_64 |
| LFortran | 0.71 | Ubuntu | x86_64 |

</center>

- a preprocessor. _metafor.f_ uses some preprocessor macros. It is known to work both with intel `fpp` and `cpp`. In particular, the console line application uses the header file ['app.inc'](https://github.com/davidpfister/fortiche/tree/master/src/app) from the ['fortiche'](https://github.com/davidpfister/fortiche) repo. 

Unit test rely on the the header file [`assertion.inc`](https://github.com/davidpfister/fortiche/tree/master/src/assertion). Since the whole framework fits in a single file, it has been added directly to the repo. 


### Building

#### Get the code

```bash
   git clone https://github.com/davidpfister/metafor.f
   cd metafor.f
```

#### Build with fpm

```sh
fpm build
fpm test
fpm run metafor-ast -- --model src         # semantic model of the library
fpm run metafor -- -o src/generated src/   # write the reflection code
(fpm run metafor -- -o tests/runtime/src/generated tests/runtime/src/)
(cd tests/runtime && fpm test)             # runtime API end to end
(fpm run metafor -- -o examples/serialization/src/generated examples/serialization/src/)
(cd examples/serialization && fpm run)     # JSON, XML and YAML serialization example
```

`metafor-ast` takes source files, folders (searched recursively for
free-form sources, skipping hidden folders and `build/`) and `fpm.toml`
manifests (the package's source folders); `--list` prints the files found.
The front end does not expand preprocessor macros (it skips `#` lines with
a warning), so sources written with macros, such as this repository's
executables and tests, are not parsed.

`metafor` takes the same inputs and writes the reflection code of their
public types to a folder (`-o DIR`, default `generated`): one submodule per
type and `registry.f90`, rewritten only when they change. Compile that folder
with the user's sources and the `metafor` library. `--include` / `--exclude`
select types by `module::type` patterns (`'shapes::*'`), `--list` prints the
types, `--check` writes nothing and fails if the folder is out of date (for
CI).

#### Use metafor in an fpm project

fpm has no pre-build hook, but a response file can run metafor before the
build. Install the executable once, from the metafor folder:

```sh
fpm install                 # or fpm install --prefix DIR; put its bin folder on the PATH
```

Then add an `fpm.rsp` file next to the project's `fpm.toml`:

```text
@build
system metafor --quiet -o src/generated src/user
option build

@run
system metafor --quiet -o src/generated src/user
option run

@test
system metafor --quiet -o src/generated src/user
option test
```

and build with `fpm @build`, `fpm @run` or `fpm @test` (arguments follow as
usual: `fpm @run -- --verbose`). metafor rewrites only the files that change,
so fpm recompiles only those. fpm goes on with the build when metafor fails,
for example on a syntax error in `src/user`: read its messages. In CI, run
`metafor --check -o src/generated src/user`, which exits with 1 when the
generated folder is out of date. The
[serialization example](https://github.com/davidpfister/metafor.f/tree/master/examples/serialization)
uses this file. In this repository, `fpm @generate` regenerates the code of
the runtime tests and of the example with the metafor being developed.

Building with ifort/ifx requires to specify the compiler name (gfortran by default)
```bash
   fpm build --compiler ifort
```
LFortran needs two flags, for the submodules and for the allocation on assignment. They are also needed to build a project that uses metafor.
```bash
   fpm build --compiler lfortran --flag "--separate-compilation --realloc-lhs-arrays"
```
With gfortran 13, add `--flag "-ffree-line-length-none"`.

Alternatively, the compiler can be set using fpm environment variables.
```bash
   set FPM_FC=ifort
```

The settings to the cpp preprocessor are specified in the file. 

```toml
[preprocess]
cpp.suffixes = ["F90", "f90"]
cpp.macros = ["_FPM"]
```
The `_FPM` macro is used to differentiate the build when compiling with _fpm_ or _Visual Studio_. This is mostly present to adapt the hard coded paths that differs in both cases.

#### Build with Visual Studio 2019

The project was originally developed on Windows with Visual Studio 2019. The repo contains the solution file (_metafor.f.sln_) to get you started with Visual Studio 2019. 

<!-- USAGE EXAMPLES -->
## Quick Start

### CLI

<center>

| Command                                  | Effect                                                    |
|------------------------------------------|-----------------------------------------------------------|
| `metafor -o DIR input...`                | Write the reflection code of the inputs to `DIR`          |
| `metafor --include 'm::*' input...`      | Reflect only matching types (repeatable)                  |
| `metafor --exclude 'm::t' input...`      | Leave matching types out                                  |
| `metafor --list input...`                | Print the types that would be reflected                   |
| `metafor --check -o DIR input...`        | Write nothing; exit 1 when `DIR` is out of date           |
| `metafor --quiet ...`                    | Print only errors                                         |
| `metafor-ast input...`                   | Print the syntax trees                                    |
| `metafor-ast --model input...`           | Print the semantic model                                  |
| `metafor-ast --full input...`            | Parse executable statements too                           |
| `metafor-ast --list input...`            | Print the files the inputs name                           |
| `metafor-ast --json input...`            | Print the syntax trees as JSON                            |
| `metafor-ast --dot input...`             | Print a class diagram of the types (Graphviz DOT)         |
| `metafor-ast --mermaid input...`         | Print a class diagram of the types (Mermaid)              |

</center>

An input is a source file, a folder (searched recursively for `.f90`, `.f95`,
`.f03`, `.f08`, `.f18` and `.f23` files, skipping hidden folders and
`build/`) or an `fpm.toml`. The default output folder is `generated`.

Patterns: `module::type`, with `*` for any characters and `?` for one. A
pattern without `::` matches the module name. Patterns compare in lower case.

### Runtime API

```fortran
use metafor
...
```

Print every field:

```fortran
f = fields(obj)
do i = 1, size(f)
    print '(a," = ",a)', f(i)%name, value_text(get(obj, i))
end do
...
```

Call only what can be called:

```fortran
b = bindings(obj)
do i = 1, size(b)
    if (b(i)%callable .and. b(i)%kind == BINDING_SUBROUTINE .and. b(i)%min_args == 0) &
        call invoke(obj, b(i)%name)
end do
...
```

Create an object from a type name, like C#'s `Activator.CreateInstance`. When
the type's module has a custom constructor (a generic interface named after
the type), the specific that matches the arguments is called. Without
arguments, and with no specific that takes none, the object is
default-initialized:

```fortran
class(*), allocatable :: obj

call create('shapes::circle_t', obj)              ! default-initialized
call create('circle_t', obj, 2.0_dp)              ! circle_t(2.0_dp)
call create('circle_t', obj, 2.0_dp, [1.0_dp, 0.0_dp])
call create('shape_t', obj, stat=st)              ! abstract: META_NOT_CREATABLE

d => find_type('circle_t')
if (allocated(d%constructor)) print *, d%constructor%min_args, d%constructor%max_args
...
```

Read a value of a known type:

```fortran
v = get(obj, 'radius')
select type (r => v%scalar)
type is (real(dp))
    print *, r
end select
...
```

### Examples

The library comes with serializers that write any reflected type to JSON,
XML or YAML and read it back: `metafor_json`, `metafor_xml` and
`metafor_yaml`. Each is self-contained and uses only `fields`, `get`, `set`
and `create`; nothing in them is specific to the types they handle.

```fortran
use metafor_json, only: to_json, from_json
use metafor_xml, only: to_xml, from_xml
use metafor_yaml, only: to_yaml, from_yaml

text = to_json(lib)                    ! or to_xml(lib), to_yaml(lib)
call from_json(text, copy, stat, msg)  ! or from_xml, from_yaml; stat /= 0: msg says why
...
```

[`examples/serialization`](https://github.com/davidpfister/metafor.f/tree/master/examples/serialization) uses them on a small library of books.

It is a separate fpm package that depends on metafor:

```sh
cd examples/serialization
fpm run
```

Its [README](https://github.com/davidpfister/metafor.f/blob/master/examples/serialization/README.md) describes the layout, how to
regenerate the reflection code and what is supported.

<!-- CONTRIBUTING -->
## Contributing

Contributions are what make the open source community such an amazing place to learn, inspire, and create. Any contributions you make are **greatly appreciated**. So, thank you for considering contributing to _metafor.f_.
Please review and follow these [guidelines](https://github.com/davidpfister/metafor.f/tree/master?tab=contributing-ov-file) to make the contribution process simple and effective for all involved. In return, the developers will help address your problem, evaluate changes, and guide you through your pull requests.

By contributing to _metafor.f_, you certify that you own or are allowed to share the content of your contribution under the same license.

<!-- LICENSE -->
## License

Distributed under the MIT License. The front end (`src/base.f90` and
`src/parser/`) is derived from [sfort](https://github.com/Beliavsky/sfort) (MIT);
`src/fs.F90` (directory listing) comes from [fformat](https://github.com/jacobwilliams/fformat) (MIT).

[![Contributors][contributors-shield]][contributors-url]
[![Forks][forks-shield]][forks-url]
[![Stargazers][stars-shield]][stars-url]
[![Issues][issues-shield]][issues-url]
[![MIT License][license-shield]][license-url]

<!-- MARKDOWN LINKS & IMAGES -->
[contributors-shield]: https://img.shields.io/github/contributors/davidpfister/metafor.f.svg?style=for-the-badge
[contributors-url]: https://github.com/davidpfister/metafor.f/graphs/contributors
[forks-shield]: https://img.shields.io/github/forks/davidpfister/metafor.f.svg?style=for-the-badge
[forks-url]: https://github.com/davidpfister/metafor.f/network/members
[stars-shield]: https://img.shields.io/github/stars/davidpfister/metafor.f.svg?style=for-the-badge
[stars-url]: https://github.com/davidpfister/metafor.f/stargazers
[issues-shield]: https://img.shields.io/github/issues/davidpfister/metafor.f.svg?style=for-the-badge
[issues-url]: https://github.com/davidpfister/metafor.f/issues
[license-shield]: https://img.shields.io/github/license/davidpfister/metafor.f.svg?style=for-the-badge
[license-url]: https://github.com/davidpfister/metafor.f/master/LICENSE
[gfortran]: https://img.shields.io/badge/gfortran-000000?style=for-the-badge&logo=gnu&logoColor=white
[gfortran-url]: https://gcc.gnu.org/wiki/GFortran
[ifort]: https://img.shields.io/badge/ifort-000000?style=for-the-badge&logo=Intel&logoColor=61DAFB
[ifort-url]: https://www.intel.com/content/www/us/en/developer/tools/oneapi/fortran-compiler.html
[fpm]: https://img.shields.io/badge/fpm-000000?style=for-the-badge&logo=Fortran&logoColor=734F96
[fpm-url]: https://fpm.fortran-lang.org/

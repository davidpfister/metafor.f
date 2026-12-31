# JSON, XML and YAML serialization

This example turns any reflected derived type into JSON, XML or YAML and
reads it back, with the serializers of the metafor library (`src/serial`).
The serializers know nothing about the types they handle. They use only the
metafor runtime API: `fields()` lists the components, `get()` reads one,
`set()` writes one and `create()` makes an object from its type name.

```fortran
use metafor_json, only: to_json, from_json
use metafor_xml, only: to_xml, from_xml
use metafor_yaml, only: to_yaml, from_yaml

type(library), target :: lib, copy
character(:), allocatable :: text, msg
integer :: stat

text = to_json(lib)                   ! or to_xml(lib), to_yaml(lib)
call from_json(text, copy, stat, msg) ! or from_xml, from_yaml; stat /= 0: msg says why
...
```

## Run

```sh
cd examples/serialization
fpm run
```

With metafor installed (`fpm install` in the metafor folder), `fpm @run`
regenerates the reflection code first (see `fpm.rsp`); `fpm @build` and
`fpm @test` do the same for the other commands.

The program fills a `library` and writes it to JSON, XML and YAML. It reads
each text back into an empty object, writes that object again and checks
that the texts are the same, and that the three formats give the same
object. It then shows how errors are reported.

## Layout

| Folder          | Contents                                                       |
|-----------------|----------------------------------------------------------------|
| `src/user`      | The user's types (`person`, `book`, `library`)                 |
| `src/generated` | The reflection code metafor writes for them (do not edit)      |
| `app`           | The demonstration program                                      |

The serializers are modules of the metafor library, one per format, each
depending only on the runtime module `metafor`:

- `metafor_json`: `to_json` and `from_json`;
- `metafor_xml`: `to_xml` and `from_xml`;
- `metafor_yaml`: `to_yaml` and `from_yaml`.

Each writes the object directly while it walks its components, and reads the
text directly into the object, after a first pass that checks the syntax: a
text with a syntax error leaves the object as it was.

After you change `src/user`, regenerate the reflection code: `fpm @run`
does it, or, from the root of metafor, `fpm @generate` or

```sh
fpm run metafor -- -o examples/serialization/src/generated examples/serialization/src/user
```

## What is supported

- Components of type integer (any kind), real (`real32`, `real64`), logical
  and character. Each can be a scalar or a rank-1 array, fixed-size or
  allocatable.
- Components whose type is itself reflected, as scalars or rank-1 arrays.
  These are written as nested objects. When such a component is not
  allocated, the reader makes it with `create()`, by the qualified name
  `type_module::type_name` from its `field_info`, and fills it from the text.
  An allocatable array of them is resized to the number of elements in the
  text.
- An unallocated component is written as `null` in JSON and YAML and left
  out of XML.
  When the text is read, a component the text does not name is left as it is.
- In XML, the elements of an array are `<item>` elements. When XML is read,
  attributes, comments and the XML declaration are skipped, and CDATA sections
  are read as text.
- In YAML, nested objects are block mappings, arrays of objects block
  sequences and arrays of scalars flow sequences (`[1, 2]`). The reader takes
  comments, the `---` and `...` markers, plain and quoted scalars and a
  sequence at the indentation of its key; not block scalars, anchors, tags or
  flow mappings other than `{}`.

## Limits

These limits keep the example short:

- Pointer, polymorphic and procedure components are skipped, and so are
  arrays of rank 2 or more.
- A fixed-size array of a derived type must have as many elements in the
  text as in the type.
- A new object is made with `create()` and no arguments, so it is
  default-initialized before the text fills it.
- When a value is read, its kind is found by trial: `set()` refuses a value of
  another kind, so the reader tries the next one.

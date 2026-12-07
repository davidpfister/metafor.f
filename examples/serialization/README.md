# JSON and XML serialization

This example turns any reflected derived type into JSON or XML and reads it
back. The serializers know nothing about the types they handle. They use only
the metafor runtime API: `fields()` lists the components, `get()` reads one,
`set()` writes one and `create()` makes an object from its type name.

```fortran
use json_serializer, only: to_json, from_json
use xml_serializer, only: to_xml, from_xml

type(library_t), target :: lib, copy
character(:), allocatable :: text, msg
integer :: stat

text = to_json(lib)                   ! or to_xml(lib)
call from_json(text, copy, stat, msg) ! or from_xml; stat /= 0: msg says why
```

## Run

```sh
cd examples/serialization
fpm run
```

With metafor installed (`fpm install` in the metafor folder), `fpm @run`
regenerates the reflection code first (see `fpm.rsp`); `fpm @build` and
`fpm @test` do the same for the other commands.

The program fills a `library_t` and writes it to JSON and XML. It reads each
text back into an empty object, writes that object again and checks that the
texts are the same. It then shows how errors are reported.

## Layout

| Folder          | Contents                                                       |
|-----------------|----------------------------------------------------------------|
| `src/user`      | The user's types (`person_t`, `book_t`, `library_t`)           |
| `src/generated` | The reflection code metafor writes for them (do not edit)      |
| `src/serial`    | The serializers                                                |
| `app`           | The demonstration program                                      |

The serializers have four modules:

- `serial_doc` is a small document tree that both formats share.
- `serial_reflect` turns an object into a tree and a tree into an object
  (`to_doc`, `from_doc`). This is the only module that uses reflection.
- `json_serializer` reads and writes the tree as JSON.
- `xml_serializer` reads and writes the tree as XML.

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
- An unallocated component is written as `null` in JSON and left out of XML.
  When the text is read, a component the text does not name is left as it is.
- In XML, the elements of an array are `<item>` elements. When XML is read,
  attributes, comments and the XML declaration are skipped, and CDATA sections
  are read as text.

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

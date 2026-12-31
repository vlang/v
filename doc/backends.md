# External backends

Shared libraries are unsupported. Combining `-shared` with `-b ext:<command>` is an error.
Select only one backend. Combining `-backend-source` with `-b ext:<command>` is also an error.

Status: experimental. The protocol below is v1 and may change until the
[pluggable targets and backends RFC](https://github.com/vlang/rfcs) is active.
Tracking issue: [vlang/v#35055](https://github.com/vlang/v/issues/35055).

`-b ext:<command>` keeps the C backend as the code generator and replaces only
the final C compile/link step with `<command>`:

```sh
v -b ext:./mybackend -cc gcc program.v
```

Everything after `ext:` is one executable path, trimmed. It is not a shell
command line: extra arguments cannot be appended there, and the command is
started directly, without a shell. A path with spaces works. On Windows a
program usually needs its `.exe` suffix.

## Protocol v1

After the C backend writes the generated C to a temporary file, the compiler
runs:

```
<command> --c <c_file> --cc <resolved_c_compiler> --os <target.os> \
          --arch <target.arch> --emit <exe|object> --out <output_path>
```

| Argument | Meaning |
| --- | --- |
| `--c` | The generated C translation unit. |
| `--cc` | The C compiler executable the driver resolved for this build. |
| `--os`, `--arch` | The target platform, as `-os`/`-arch` selected it. |
| `--emit` | `object` for `-is_o` or an output ending in `.o`, `exe` otherwise. |
| `--out` | Where the backend must write its single artifact. |

The backend must:

1. Exit with code 0.
2. Write a non-empty artifact to `--out`, of the requested kind.

Any other outcome is a compilation error that names the backend and includes
its output. `-v` (or `-showcc`) prints the exact command before it runs. The
compiler gives the backend a temporary directory under `os.vtmp_dir()` for the
artifact and removes it on success and on failure, so a partial artifact never
reaches the output path.

`examples/backend/ext_c_backend.v` is a reference implementation in V: it
parses these arguments and asks `--cc` to build `--out` from `--c`.

## Why C is the first IR level

The C backend already produces a complete, target-aware translation unit, so
the first external protocol can be a thin wrapper over it: a new target gets a
working backend without touching the compiler, and the C toolchain remains the
portable fallback. This is the RFC's recommended first step for a new target.

The next level is the versioned SSA IR (`v-ir 1`): a text format with a
versioned header, `--ir`/`--ir-level` arguments and a target JSON file, for
backends that want architecture-neutral input instead of C. That level is not
implemented yet; when it lands it will be a separate IR level of the same
protocol, selected explicitly, and the C level stays available.

## Versioning

- The protocol is v1: the argument names above are the contract.
- The SSA IR carries its own `v-ir 1` header once it exists, so a backend can
  reject an IR it does not understand.
- The target manifest schema is versioned separately.
- A mismatch is an error naming both versions; the contracts stay experimental
  until the RFC is active and documented as stable here.

## Security

- The external command runs only when the user writes `-b ext:<command>` on
  the command line (or in `VFLAGS`). Nothing in a project manifest or source
  file starts it automatically.
- The command is executed directly with an argument vector, never through a
  shell, so the generated paths cannot be interpreted as shell syntax.
- The compiler prints the command under `-v` before running it.
- A backend is arbitrary code with the user's privileges. Treat an unfamiliar
  one like any other executable you would run. Sandboxing is a future
  possibility, not a guarantee of v1.

## Limitations of the C level

The protocol passes one C file and one C compiler executable. Extra native
inputs (`#flag` C sources, objects), include/link search paths and per-target
driver flags are not forwarded; a backend that needs them must handle them
itself or use a build whose C file is self-contained. For example, an object
build with the default Boehm GC needs `gc.h` on the include path, so use
`-gc none` (or a backend that knows the collector's paths) for `--emit object`.
The reference backend adds `-municode` for a Windows MinGW GCC because V's
generated C defines `wmain`.

## Related

- [RFC: pluggable targets and backends](https://github.com/vlang/rfcs)
- [Tracking issue vlang/v#35055](https://github.com/vlang/v/issues/35055)
- [Target manifests and C compiler selection](c_compiler_selection.md)

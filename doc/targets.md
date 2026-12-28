# Target manifests

A target manifest describes a platform as data: its OS, architecture, data
model, libc mode, entry point, linker script, file families and backend name.
The compiler reads one with `-target <file>` and can print the resolved
specification with `-dump-target`.

The manifest is contract 1 of the pluggable targets proposal. The platform
module and backend contracts are later phases. Tracking issue:
[vlang/v#35055](https://github.com/vlang/v/issues/35055).

Status: experimental (Phase B). A manifest supplies the OS and architecture and
pairs with a platform module: `platform_dir` (or `-platform`) supplies the
runtime, `libc: none` selects the freestanding profile, and `defines`,
`preludes`, `linker_script`, `entry` and `threads` reach the build. The pointer
width of the data model and `endian` reach it too; `long`, `int`, `char_signed`
and `suffixes` are still printed only.

## CLI

```sh
v -target boards/cortex_m7.target.json src/main.v
v -target boards/cortex_m7.target.json -dump-target src/main.v
v -target=boards/cortex_m7.target.json src/main.v
v -dump-target
```

- `-target <file>` and `-target=<file>` read a manifest. Paths inside it
  resolve against the manifest's directory.
- `-dump-target` prints the resolved specification as JSON to stdout and exits
  with status 0 before compiling anything. Without `-target` it describes the
  host target, or the `-os`/`-arch` pair when one is given.
- A manifest OS or architecture that conflicts with an explicitly passed
  `-os`/`-arch` is an error. The two must agree.
- When the manifest names an OS or architecture this compiler does not know,
  the build needs a platform directory (`-platform <dir>`, or `platform_dir`
  in the manifest) that supplies the runtime. Without one it is refused; see
  [vlang/v#35055](https://github.com/vlang/v/issues/35055).

## Schema v1

Required fields: `schema`, `name`, `os`, `arch`. Everything else has a
default. Unknown keys are ignored in this phase; a schema bump handles forward
compatibility.

| Field | Type | Default | Meaning |
| --- | --- | --- | --- |
| `schema` | int | - | Must be `1` for this version |
| `name` | string | - | Unique target name |
| `os` | string | - | OS name; may be unknown to the compiler |
| `family` | string | `os` | `bare`, `unix`, `windows`, ... |
| `arch` | string | - | Architecture name |
| `triple` | string | derived | Canonical triple, `${arch}-${os}` when omitted |
| `aliases` | []string | `[]` | Accepted spellings |
| `data_model` | object | Known architecture or host | `pointer`, `long`, `int` in bytes, `char_signed` |
| `endian` | string | Architecture or `little` | `little` or `big` |
| `float_abi` | string | `hard` | `hard`, `soft` or `softfp` |
| `libc` | string | `hosted` | `hosted`, `none` or `custom` |
| `threads` | bool | `true` | Thread support |
| `object_format` | string | Known target or `elf` | `elf`, `macho`, `coff` or `raw` |
| `entry` | string | `main` | Entry symbol |
| `linker_script` | string | `` | Path, relative to the manifest |
| `platform_dir` | string | `` | Path, relative to the manifest |
| `backend` | string | `c` | Backend name or `ext:<cmd>` |
| `profile` | string | `` | Named preset, e.g. `freestanding` |
| `preludes` | []string | `[]` | `-custom-prelude` entries |
| `defines` | []string | `[]` | Additional `-d` values |
| `suffixes` | []string | `[]` | File-suffix families claimed |

The data model is a nested object:

| Field | Type | Meaning |
| --- | --- | --- |
| `pointer` | int | Pointer width in bytes |
| `long` | int | C `long` width in bytes |
| `int` | int | C `int` width in bytes |
| `char_signed` | bool | Whether plain `char` is signed |

## Validation

`-target` validates the manifest before anything else:

- `schema` must be `1`.
- `name`, `os` and `arch` must not be empty.
- `endian` is `little` or `big`; `libc` is `hosted`, `none` or `custom`;
  `object_format` is `elf`, `macho`, `coff` or `raw`; `float_abi` is `hard`,
  `soft` or `softfp`.
- The widths of a given `data_model` must be greater than 0.
- For a known OS and architecture, explicit `data_model.pointer` and `endian`
  values must agree with the compiler's target. Both `-dump-target` and
  compilation report conflicts.
- `linker_script`, `platform_dir` and every `preludes` entry must be relative
  paths that stay inside the manifest's directory. Absolute paths and `..`
  escapes are rejected.

## Resolution order

Later steps win:

1. Host defaults.
2. Built-in target knowledge (`vlib/v/pref/os_targets.v`).
3. `v.mod` fields.
4. The target manifest from `-target`.
5. Explicit command-line flags (`-os`, `-arch`, `-b`, `-cc`, ...).

In this phase a manifest that disagrees with an explicit `-os`/`-arch` is
reported as a conflict instead of being silently overridden.

## Example

[examples/targets/linux_amd64.target.json](../examples/targets/linux_amd64.target.json)
spells out every field of a Linux amd64 target. A minimal manifest only needs:

```json
{
  "schema": 1,
  "name": "cortex-m7",
  "os": "none",
  "arch": "arm32"
}
```

## Integration with a platform module

A target manifest alone can describe a platform; paired with a platform
module it can compile for a target the compiler does not know. The platform
module is the runtime contract described in [bare_metal.md](bare_metal.md): a
directory of V files, normally `module builtin`, providing the hooks the
freestanding `builtin` expects.

A board directory:

```text
myboard/
  target.json
  link.ld
  board_prelude.v
  platform/
    start.v
    runtime.v
    allocator.v
```

`myboard/target.json`:

```json
{
  "schema": 1,
  "name": "myboard",
  "os": "none",
  "family": "bare",
  "arch": "arm32",
  "libc": "none",
  "threads": false,
  "entry": "_start",
  "linker_script": "link.ld",
  "platform_dir": "platform",
  "defines": ["myboard"],
  "preludes": ["board_prelude.v"]
}
```

Build with the manifest, override the runtime, or inspect the result:

```sh
v -target myboard/target.json -o firmware.elf src/main.v
v -target myboard/target.json -platform other_runtime/ src/main.v
v -target myboard/target.json -dump-target
```

What each field does in a build:

| Field | Applied as |
| --- | --- |
| `os`, `arch` | The resolved target; an unknown pair needs a platform directory |
| `data_model.pointer` | The pointer width of the resolved target |
| `endian` | The byte order of the resolved target |
| `platform_dir` | The runtime directory, overridden by `-platform` |
| `libc: none` | The freestanding profile (like `-freestanding`); needs a platform directory |
| `defines` | Added to the user defines, like `-d` |
| `preludes` | Parsed as program sources before the input files |
| `linker_script` | `-Wl,-T,<path>` at the final link, never for `-o file.c` or object output |
| `entry` | `-Wl,-e,<entry>` at the final link, never for `-o file.c` or object output |
| `threads: false` | The `no_threads` define; see below |

CLI flags win over the manifest: `-platform` overrides `platform_dir`, and an
explicit `-os`/`-arch` must agree with the manifest.

`threads: false` only records the `no_threads` define. v1 has no threadless
runtime of its own, so the platform module supplies thread stubs, and `spawn`
is not rejected yet. The linker-script and entry flags use the GNU spelling
and are refused with the MSVC toolchain, which has no linker-script
equivalent. External backend protocol v1 has no linker arguments, so an external
link rejects a manifest that requests a linker script or entry symbol.

## What is still missing

- A custom C toolchain and sysroot: #32356 owns triples, toolchains and
  sysroots; this integration only consumes the host C compiler.
- The rest of the data model and the suffix families: `long`, `int`,
  `char_signed` and `suffixes` are validated, defaulted and printed by
  `-dump-target`, but not yet applied to code generation.
- A contract test for the required platform declarations: a missing hook is
  reported by the linker today, not by the compiler.

## Known limits

- `libc: custom` selects no runtime by itself: without a platform directory it
  builds like `hosted`, and with one it still needs `-freestanding` or
  `-syscalls`. Only the `hosted` and `none` modes are wired.
- `libc: hosted` does not disable the platform directory: the platform module
  supplies the runtime when a profile flag is given, and that flag decides
  whether the C library is linked (`-syscalls` links it, plain
  `-freestanding` does not).
- `threads: false` only records the `no_threads` define (see above).
- `data_model.long`, `data_model.int` and `char_signed` are not consumed: the C
  backend keeps its own target tables. `data_model.pointer` and `endian` are.
- `$if unix` and `$if posix` answer from `os != windows`, so a manifest OS such
  as `none` counts as unix.

## Limitation

`data_model.long`, `data_model.int`, `char_signed` and `suffixes` are not
consumed yet: they are validated, defaulted and printed, while the C backend
keeps its own target tables. Follow
[vlang/v#35055](https://github.com/vlang/v/issues/35055) for progress.

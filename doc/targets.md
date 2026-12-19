# Target manifests

A target manifest describes a platform as data: its OS, architecture, data
model, libc mode, entry point, linker script, file families and backend name.
The compiler reads one with `-target <file>` and can print the resolved
specification with `-dump-target`.

The manifest is contract 1 of the pluggable targets proposal. The platform
module and backend contracts are later phases. Tracking issue:
[vlang/v#35055](https://github.com/vlang/v/issues/35055).

Status: experimental (Phase B). Only the OS and architecture are applied to a
build; the remaining fields are validated, defaulted and printed.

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
  the build is refused. Custom targets need the platform contract, which is
  not part of this phase; see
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
| `arch` | string | host | Architecture name |
| `triple` | string | derived | Canonical triple, `${arch}-${os}` when omitted |
| `aliases` | []string | `[]` | Accepted spellings |
| `data_model` | object | host | `pointer`, `long`, `int` in bytes, `char_signed` |
| `endian` | string | `little` | `little` or `big` |
| `float_abi` | string | `hard` | `hard`, `soft` or `softfp` |
| `libc` | string | `hosted` | `hosted`, `none` or `custom` |
| `threads` | bool | `true` | Thread support |
| `object_format` | string | `elf` | `elf`, `macho`, `coff` or `raw` |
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
- `linker_script` and `platform_dir` must be relative paths that stay inside
  the manifest's directory. Absolute paths and `..` escapes are rejected.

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

## Limitation

This phase applies only the OS and architecture of a manifest. A target the
compiler already knows compiles as before; a target it does not know is
refused, because the runtime and platform module that would make it buildable
are the next contracts. Follow
[vlang/v#35055](https://github.com/vlang/v/issues/35055) for progress.

# vcompute

`vcompute` builds shader programs declared in an optional `.vcompute` manifest
into target artifacts plus `program.vmeta` reflection metadata. The metadata
contract lives in [`vlib/compute`](../../../vlib/compute/README.md).

## Usage

```sh
vcompute check project.vcompute
vcompute build project.vcompute
vcompute build project.vcompute --out build/compute --cache .shader-cache
vcompute build project.vcompute --no-cache
vcompute build project.vcompute --slangc /path/to/slangc --wgsl-validator /path/to/naga
```

`check` validates the manifest and that every declared source exists. `build`
compiles each program and writes `<out>/<program>/program.vmeta`; the default
output directory is `build/compute` next to the manifest.

## Manifest

```toml
version = 1

[[program]]
name = "vector_add"
source = "kernels/vector_add.slang"
entries = ["main"]
targets = ["spirv"]

[[program]]
name = "blit"
source = "kernels/blit.wgsl"
entries = ["main"]
targets = ["wgsl", "spirv"]
```

Program names must be plain file names. Sources are relative to the manifest
and end in `.slang` or `.wgsl`.

## Toolchain

- `.slang` sources are compiled with `slangc`; its `-reflection-json` output is
  mapped to entry points, workgroup sizes and resource bindings. A Slang
  program declares one entry point (the metadata schema records one artifact per
  target).
- `.wgsl` sources are validated and translated with `naga`. WGSL declares its
  bindings and workgroup size explicitly, so they are read from the source.
  Reflection supports uniform and storage buffers, textures and samplers.
  Array bindings retain the full element type in metadata. For example,
  `array<array<f32, 4>, 8>` has element type `array<f32, 4>`.
  Specify group and binding indices and workgroup dimensions as decimal integer
  literals. The builder rejects unresolved constants in these attributes.

Tools are found from the flag, then the `SLANGC` / `NAGA` environment
variables, then `PATH`.

## Caching

Builds are cached under `<out>/.cache` keyed by the program declaration, source
contents, shader-tool version and a cache format version. A cache hit is
verified against the metadata's artifact hashes before it is trusted; a damaged
entry is rebuilt. `--cache <dir>` moves the cache and `--no-cache` disables it.
Slang cache entries also include the contents of dependencies reported by
`slangc -depfile` for each target. A missing or unreadable dependency list
disables cache reuse for that program.

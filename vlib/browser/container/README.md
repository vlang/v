# browser.container

Browser-side WASI container foundation.

- `read_oci_layout` parses an OCI image layout (`oci-layout`, `index.json`, manifest, config).
- `extract_oci_layout` applies gzip or raw tar layers to an in-memory `browser.fs`
  filesystem, including OCI whiteouts, with size and entry limits.
  File whiteouts and opaque markers apply at the root and in subdirectories. They hide
  lower-layer files while preserving files added in the same layer, regardless of tar order.
  `LayerExtractOptions.max_total_size` counts file data bytes and `max_entries` counts
  file entries across the entire image. Overwriting a file still counts toward both limits.
  Empty files are preserved and truncate any existing file at the same path.
- `ContainerSpec` and `ContainerStatus` are the control-plane types.
- `wasi_shim.js` provides WASI Preview 1 stdio, args, env, clock, random, and a small
  in-memory filesystem.
- `container_worker.js` runs a WASM guest in a worker.
- `runtime.js` is the main-thread controller (`start`, `write`, `stop`, events).

The worker also supplies a `browser` host namespace. A guest can declare:

```v
@[wasm_import_namespace: 'browser']
fn WASM.host_seed() int
```

Real OCI Linux images need a WASM conversion step such as `container2wasm`; this runtime
executes WASI modules and does not emulate a full Linux kernel.

The extracted rootfs is a V `MemoryFileSystem`. `rootfs_files_json` encodes it for
the worker's `files` object, with every file base64 encoded so binaries survive JSON,
and `container_start_rootfs` passes it to `container_start`. The WASI shim decodes
`{"base64": "..."}` entries back into bytes.

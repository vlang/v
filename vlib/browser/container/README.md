# browser.container

Browser-side WASI container foundation.

- `read_oci_layout` parses an OCI image layout (`oci-layout`, `index.json`, manifest, config).
- `extract_oci_layout` applies gzip or raw tar layers to an in-memory `browser.fs`
  filesystem, including OCI whiteouts, with size and entry limits.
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

The extracted rootfs is a V `MemoryFileSystem`. Passing a whole binary rootfs into the JS
worker automatically is not implemented yet; the worker currently accepts its `files`
object, and text files can be supplied directly.

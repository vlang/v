# browser.container

Browser-side WASI container foundation.

- `read_oci_layout` parses an OCI image layout (`oci-layout`, `index.json`, manifest, config).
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

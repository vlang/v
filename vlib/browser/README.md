# browser

Browser-facing foundation for V programs compiled with the JavaScript backend.

The browser target is a family, not a single code generator:

- JavaScript is the host and reaches the DOM, WebGL/WebGPU, workers, and files.
- WebAssembly is an optional compute module loaded by the JavaScript host.
- Browser filesystems and container runtimes are runtime services, not codegen
  features.

## Modules

| Module | Purpose |
| --- | --- |
| `browser` | Capability detection, canvas lookup, secure-context helpers |
| `browser.fs` | Memory VFS and OPFS helpers |
| `browser.gpu` | WebGL2 and WebGPU surface helpers |
| `browser.worker` | Worker creation and messaging |
| `browser.codec` | WebCodecs audio/video wrappers |
| `browser.network` | Fetch, WebSocket, and WebTransport helpers |
| `browser.hybrid` | JS runtime connecting WASM memory, JS, and WebGPU |
| `browser.container` | OCI metadata/layers, WASI shim, worker controller |
| `browser.virtual` | v86 OS VM control adapter |

## Surface selection

`Capabilities.storage_buckets` reports whether the page can access `navigator.storageBuckets`.

`detect_capabilities()` returns a `Capabilities` value covering GPU, compute, storage,
documents, media, networking, workers, devices, identity, and PWA surfaces. The `select_*`
helpers choose the best available option for a category:

```v ignore
caps := browser.detect_capabilities()
gpu := browser.select_gpu(caps)
storage := browser.select_storage(caps)
```

Detection is not permission. APIs such as camera, clipboard, notifications, USB, and file
pickers still need user activation or a permission grant.

## Support policy

Use feature detection rather than browser sniffing. WebGL2 and OPFS are the
portable baseline; WebGPU, WebCodecs, WebTransport, SharedArrayBuffer, and File
System Access are capability-gated. Shared memory needs a cross-origin isolated
page (COOP/COEP).

The `v browser` tool serves browser output with those headers.

The V3 JavaScript backend may print a cosmetic `unsupported struct init` warning for
`Capabilities`; the fields are assigned after initialization, so detection still works.

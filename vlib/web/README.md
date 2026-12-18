# web

Browser-facing foundation for V programs compiled with the JavaScript backend.

The web target is a family, not a single code generator:

- JavaScript is the host and reaches the DOM, WebGL/WebGPU, workers, and files.
- WebAssembly is an optional compute module loaded by the JavaScript host.
- Browser filesystems and container runtimes are runtime services, not codegen
  features.

## Modules

| Module | Purpose |
| --- | --- |
| `web` | Capability detection, canvas lookup, secure-context helpers |
| `web.fs` | Memory VFS and OPFS helpers |
| `web.gpu` | WebGL2 and WebGPU surface helpers |
| `web.worker` | Worker creation and messaging |
| `web.codec` | WebCodecs audio/video wrappers |
| `web.network` | Fetch, WebSocket, and WebTransport helpers |
| `web.hybrid` | JS runtime connecting WASM memory, JS, and WebGPU |

## Surface selection

`detect_capabilities()` returns a `Capabilities` value covering GPU, compute, storage,
documents, media, networking, workers, devices, identity, and PWA surfaces. The `select_*`
helpers choose the best available option for a category:

```v ignore
caps := web.detect_capabilities()
gpu := web.select_gpu(caps)
storage := web.select_storage(caps)
```

Detection is not permission. APIs such as camera, clipboard, notifications, USB, and file
pickers still need user activation or a permission grant.

## Support policy

Use feature detection rather than browser sniffing. WebGL2 and OPFS are the
portable baseline; WebGPU, WebCodecs, WebTransport, SharedArrayBuffer, and File
System Access are capability-gated. Shared memory needs a cross-origin isolated
page (COOP/COEP).

The `v web` tool serves browser output with those headers.

The V3 JavaScript backend may print a cosmetic `unsupported struct init` warning for
`Capabilities`; the fields are assigned after initialization, so detection still works.

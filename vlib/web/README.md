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
| `web.fs` | Memory and browser filesystem backends |
| `web.gpu` | WebGL2 and WebGPU surface helpers |
| `web.worker` | Worker creation and messaging |
| `web.codec` | WebCodecs audio/video wrappers |
| `web.network` | Fetch, WebSocket, and WebTransport helpers |

## Support policy

Use feature detection rather than browser sniffing. WebGL2 and OPFS are the
portable baseline; WebGPU, WebCodecs, WebTransport, SharedArrayBuffer, and File
System Access are capability-gated. Shared memory needs a cross-origin isolated
page (COOP/COEP).

The `v web` tool serves browser output with those headers.

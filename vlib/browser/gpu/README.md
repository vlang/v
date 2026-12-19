# browser.gpu

Browser graphics helpers for the JavaScript backend.

- `gpu_init(canvas, width, height)` tries WebGPU, then WebGL2. It returns a promise resolving to
  `"webgpu"`, `"webgl2"`, or `"none"`.
- `gpu_clear`, `gpu_resize`, and `gpu_kind` operate on the initialized surface.
- `webgl2_*` exposes low-level WebGL2 context, resize, clear, and limit queries.
- `webgpu_*` exposes adapter and device requests as browser promises.

The selected backend is also recorded in `canvas.dataset.gpu`, which is useful from DevTools and
from code that only has the DOM element.

WebGPU is not available in every browser (Firefox disabled it by default as of late 2026, and
Safari support is version-dependent). WebGL2 is the required fallback.

Because the V3 JavaScript backend does not support struct methods yet, these APIs are free
functions and opaque `JS.Any` handles.

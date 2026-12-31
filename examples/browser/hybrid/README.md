# hybrid WASM + JS + WebGPU

One program split across three parts:

```text
part.v (V) ──v -b wasm──▶ part.wasm
                             │  memory + __v_alloc + fill/checksum
                             ▼
main.js (JS) ──────────▶ runtime.js ──WebGPU──▶ square.wgsl
                             │                    │
                             └──── readback ◀─────┘
```

- **WASM part** (`part.v`): owns a linear-memory buffer, fills it, and checksums it.
- **JS part** (`main.js` + `runtime.js`): allocates in WASM memory, uploads to WebGPU,
  reads the result back, and writes it into WASM memory again.
- **WebGPU part** (`square.wgsl`): computes `x * x + 1` for every element.

## Run

```sh
v run build.vsh
node test.mjs
v browser serve dist
```

Open the served URL. `node test.mjs` checks the WASM buffer ABI without needing a GPU.

## Connector ABI

The WASM module exports:

- `memory` - linear memory
- `__v_alloc(size) -> ptr` - V's bump allocator
- `fill(ptr, len, seed)` - writes `len` floats
- `checksum(ptr, len) -> f32` - sums the buffer

`runtime.js` provides `allocF32`, `writeF32`, `readF32`, `loadWasm`, and `runCompute`.
The WebGPU shader binds the input at `@binding(0)` and the output at `@binding(1)`, with
`@workgroup_size(64)`.

## Limits

- Data is copied WASM -> GPU and GPU -> WASM. Zero-copy would need mapped staging buffers
  and a more careful lifetime protocol.
- WebGPU is required for the GPU pass; the WASM ABI test runs without it.
- The V WASM backend supports a subset of V. This example uses scalar pointers, loops, and
  primitive arrays.
- `__v_alloc` is a bump allocator. Allocate after the last possible memory growth, or
  recreate typed-array views after growth.

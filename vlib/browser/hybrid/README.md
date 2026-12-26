# browser.hybrid

`runtime.js` connects three browser execution surfaces:

- WebAssembly for V-compiled compute and linear memory
- JavaScript for orchestration
- WebGPU compute or render passes

It provides `instantiateWasm`, `loadWasm`, `allocBytes`, `allocF32`, `writeF32`, `readF32`,
`createGpuDevice`, and `runCompute`. The WASM module must export `memory` and
`__v_alloc`; `runCompute` binds the input at `@binding(0)` and the output at
`@binding(1)`.

See `examples/browser/hybrid` for a complete build and browser demo.

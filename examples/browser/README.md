# browser examples

These examples use the V3 JavaScript backend and the `vlib/browser` modules.

Build the GPU/OPFS demo (requires a JS backend with `JS.eval` and free-function support):

```sh
v -b js -o examples/browser/gpu_opfs.js examples/browser/gpu_opfs.v
v browser serve examples/browser
```

Then open <http://127.0.0.1:3000/>.

To print detected browser capabilities instead:

```sh
v -b js -o examples/browser/capabilities.js examples/browser/capabilities.v
```

The examples are also smoke-tested against WebGPU, the WebGL2 fallback, and OPFS.

For the WASM + JS + WebGPU connector, see [hybrid/](hybrid/).

For a WASI container in a worker, see [container/](container/). For a v86 OS VM
adapter, see [vm/](vm/).

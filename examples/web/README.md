# web examples

These examples use the V3 JavaScript backend and the `vlib/web` modules.

Build the GPU/OPFS demo (requires a JS backend with `JS.eval` and free-function support):

```sh
v -b js -o examples/web/gpu_opfs.js examples/web/gpu_opfs.v
v web serve examples/web
```

Then open <http://127.0.0.1:3000/>.

To print detected browser capabilities instead:

```sh
v -b js -o examples/web/capabilities.js examples/web/capabilities.v
```

The examples are also smoke-tested against WebGPU, the WebGL2 fallback, and OPFS.

For the WASM + JS + WebGPU connector, see [hybrid/](hybrid/).

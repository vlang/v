# browser VM example

The mock page verifies backend selection and the V control adapter without
downloading an OS:

```sh
v -b js -path vlib -o dist/vm_probe.js vm_probe.v
v browser serve dist
```

It selects `v86` for `x86`, and the QEMU-WASM contract for `x86_64` and `arm64`.

## Real OS boot

`boot/` boots a real 32-bit Linux under v86, with the adapter controlling it:

```sh
cd boot
v run build.vsh
v browser serve dist
```

`build.vsh` downloads `libv86.js`, `v86.wasm`, the SeaBIOS files, and a small
Linux image, compiles `v86_boot.v` with the JS backend, and copies the page into
`dist/`. Serial output appears in the browser console and the VGA screen in the
page. The download requires network access; the assets stay out of the repository.

## 64-bit AMD and ARM

`qemu/` boots 64-bit Linux on `x86_64` and `arm64` through a concrete
`globalThis.QemuWasm.create(options)` implementation:

```sh
cd qemu
v run build.vsh x86_64   # or arm64
v browser serve dist/x86_64
```

See `qemu/README.md` for the asset sources and limits.

OS images and emulator builds are not bundled. Check their licenses, and keep
guest memory below the browser's WASM memory limit.

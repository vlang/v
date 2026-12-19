# browser VM example

The mock page verifies backend selection and the V control adapter without
downloading an OS:

```sh
v -b js -path vlib -o dist/vm_probe.js vm_probe.v
v browser serve dist
```

It selects `v86` for `x86`, and the QEMU-WASM contract for `x86_64` and `arm64`.

For a real OS:

- 32-bit x86: load `libv86.js`, then supply BIOS, VGA BIOS, and disk image URLs.
- 64-bit AMD or ARM: supply a QEMU-WASM build that implements
  `globalThis.QemuWasm.create(options)`, plus the kernel, initrd, and disk image.

OS images and emulator builds are not bundled. Check their licenses, and keep
guest memory below the browser's WASM memory limit.

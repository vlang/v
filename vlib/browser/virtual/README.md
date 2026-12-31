# browser.virtual

Control adapter for running an operating system in the browser.

## Backends

| Architecture | Backend | Status |
| --- | --- | --- |
| `x86` / `i686` | [v86](https://github.com/copy/v86) | Boots 32-bit Linux |
| `x86_64` / `amd64` | QEMU-WASM contract | Adapter implemented; needs a QEMU-WASM build |
| `arm` / `arm64` | QEMU-WASM contract | Adapter implemented; needs a QEMU-WASM build |
| `riscv64` | QEMU-WASM contract | Adapter implemented; needs a QEMU-WASM build |

`backend_for_arch` selects `v86` for 32-bit x86 and `qemu_wasm` for everything
else. `is_64_bit` recognizes AMD64, ARM64, and RISC-V 64.

`VmConfig.wasm_path` points v86 at its `v86.wasm`. v86 loads that module
asynchronously, so `vm_start` queues the start until its `emulator-ready` event.

## QEMU-WASM contract

Load a QEMU-WASM build that exposes:

```js
globalThis.QemuWasm = {
  create(options) { /* returns a VM handle */ }
};
```

`options` contains `screen_container`, `architecture`, `machine`,
`module_url`, `cmdline`, `bios_url`, `kernel_url`, `initrd_url`, `disk_url`,
`disk_kind`, `qemu_args`, `memory_mb`, and `autostart`. When `qemu_args` is
non-empty it is the complete QEMU command line; otherwise the backend builds one
from the kernel, initrd, disk, and machine fields.

The returned handle must implement the same control surface as v86:

- `run()`, `stop()`, `restart()`, `destroy()`
- `keyboard_send_scancodes(codes)`
- `serial0_send(text)`
- `add_listener(name, callback)`
- `save_state()`, `restore_state(state)`

`vm_create`, `vm_start`, `vm_stop`, `vm_reset`, `vm_destroy`, `vm_send_serial`,
`vm_send_scancodes`, `vm_on_serial`, `vm_save_state`, and
`vm_restore_saved_state` are backend-neutral.

## Limits

WASM32 browsers have a 4 GiB address-space ceiling and usually much less usable
memory. A guest that needs 8 GiB, such as the Vinix nightly image, cannot boot in
a browser VM as-is. Emulation speed also depends on the QEMU-WASM build and
whether it includes a JIT.

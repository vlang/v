# browser.virtual QEMU-WASM example

Boots a 64-bit Linux in the browser with QEMU compiled to WebAssembly and drives
it through `browser.virtual`.

| Architecture | Machine | Guest |
| --- | --- | --- |
| `x86_64` | `pc` | Alpine Linux |
| `arm64` | `raspi3ap` | Raspberry Pi 3 AArch64 BusyBox |

## Build

The JS backend is required. Assets are downloaded on the first run and are not
committed.

```sh
# 64-bit AMD
v run build.vsh x86_64
v browser serve dist/x86_64

# 64-bit ARM
v run build.vsh arm64
v browser serve dist/arm64
```

Open the served page and wait. Under TCG in WebAssembly the boot takes a few
minutes. The serial console appears in the terminal; guest input can be sent
with `vm_send_serial`.

## How it works

`qemu_wasm.js` implements the `globalThis.QemuWasm.create(options)` contract that
`browser.virtual` selects for non-x86 architectures. It:

- builds a QEMU command line from `VmConfig.qemu_args` (or from the kernel,
  initrd, disk, and machine fields);
- loads the Emscripten QEMU module named by `VmConfig.module_url`;
- connects the guest serial port to an xterm-pty terminal;
- exposes `run`, `stop`, `restart`, `destroy`, `serial0_send`,
  `keyboard_send_scancodes`, `add_listener`, `save_state`, and `restore_state`.

The page loads the upstream Emscripten loader scripts, which place the kernel,
initrd, and rootfs into QEMU's virtual filesystem before the module starts.

`stop` sends QEMU's `Ctrl-A x`; `restart` uses the monitor's `system_reset`.
`save_state` and `restore_state` are not supported by this backend.

## Sources and licenses

Assets come from the [QEMU Wasm demo](https://github.com/ktock/qemu-wasm-demo)
(Apache-2.0), [QEMU Wasm](https://github.com/ktock/qemu-wasm), and Alpine Linux
and Raspberry Pi kernel packages. Check their licenses before redistributing.
QEMU is GPL-2.0; the demo images include Alpine Linux and a Raspberry Pi kernel.

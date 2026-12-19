# browser.virtual

Control adapter for running an x86 operating system in the browser with
[v86](https://github.com/copy/v86).

- `VmConfig` describes BIOS, VGA BIOS, disk image, memory, and autostart settings.
- `VmStatus` tracks stopped/starting/running/paused.
- `vm_create`, `vm_start`, `vm_stop`, `vm_reset`, `vm_destroy`, `vm_send_serial`,
  `vm_send_scancodes`, `vm_on_serial`, `vm_save_state`, and `vm_restore_saved_state`
  wrap the v86 control surface.

The v86 library and OS images are not bundled. Load `libv86.js`, provide BIOS files and
a disk image, then boot. A Linux or FreeDOS image can be used; check each image's license.

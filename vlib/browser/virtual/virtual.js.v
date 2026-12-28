module virtual

import browser.internal.jsvalue as _

// vm_supported reports whether a VM backend is loaded for the configured
// architecture. Call vm_supported_for with "x86", "x86_64", "arm64", etc.
pub fn vm_supported_for(architecture string) bool {
	JS.eval('globalThis.__vbrowser_vm_supported = (arch) => { const a = String(arch).toLowerCase(); if (["x86", "i386", "i686", "x86_32"].includes(a)) return typeof V86 !== "undefined"; return typeof QemuWasm !== "undefined"; }')
	return bool(JS.__vbrowser_vm_supported(architecture))
}

// vm_supported reports whether any supported VM library is loaded.
pub fn vm_supported() bool {
	return bool(JS.eval('typeof V86 !== "undefined" || typeof QemuWasm !== "undefined"'))
}

// vm_create boots a VM into the element with `screen_id`. `config_json` has
// the fields of VmConfig. The backend is selected from `architecture` unless
// `backend` is explicitly "v86" or "qemu_wasm".
pub fn vm_create(screen_id string, config_json string) JS.Any {
	JS.eval('globalThis.__vbrowser_vm_create = (id, json) => { const c = JSON.parse(json); const arch = String(c.architecture || "x86").toLowerCase(); const x86 = ["x86", "i386", "i686", "x86_32"].includes(arch); const backend = c.backend && c.backend !== "auto" ? c.backend : (x86 ? "v86" : "qemu_wasm"); const screen = document.getElementById(id); if (backend === "v86") { if (typeof V86 === "undefined") throw new Error("V86 is not loaded"); const disk = {}; disk[c.disk_kind || "cdrom"] = { url: c.disk_url }; const vm = new V86({ screen_container: screen, wasm_path: c.wasm_path || undefined, bios: { url: c.bios_url }, vga_bios: { url: c.vga_bios_url }, memory_size: (c.memory_mb || 128) * 1024 * 1024, autostart: !!c.autostart, ...disk }); vm.__vbrowser_ready = false; vm.add_listener("emulator-ready", () => { vm.__vbrowser_ready = true; if (vm.__vbrowser_start_pending) { vm.__vbrowser_start_pending = false; vm.run(); } }); return vm; } if (backend === "qemu_wasm") { if (typeof QemuWasm === "undefined") throw new Error("QemuWasm is not loaded"); return QemuWasm.create({ screen_container: screen, architecture: arch, machine: c.machine || ((arch.startsWith("arm") || arch === "riscv64") ? "virt" : "q35"), module_url: c.module_url, cmdline: c.cmdline, bios_url: c.bios_url, kernel_url: c.kernel_url, initrd_url: c.initrd_url, disk_url: c.disk_url, disk_kind: c.disk_kind || "cdrom", qemu_args: c.qemu_args || [], memory_mb: c.memory_mb || 128, autostart: !!c.autostart }); } throw new Error("unknown VM backend: " + backend); }')
	return JS.__vbrowser_vm_create(screen_id, config_json)
}

// vm_start runs the VM. v86 finishes loading its WASM module asynchronously,
// so a start requested before its `emulator-ready` event is queued.
pub fn vm_start(handle JS.Any) {
	JS.eval('globalThis.__vbrowser_vm_start = (h) => { if (typeof h.is_running === "function" && h.__vbrowser_ready === false) { h.__vbrowser_start_pending = true; return; } h.run(); }')
	JS.__vbrowser_vm_start(handle)
}

// vm_stop stops the VM.
pub fn vm_stop(handle JS.Any) {
	JS.eval('globalThis.__vbrowser_vm_stop = (h) => h.stop()')
	JS.__vbrowser_vm_stop(handle)
}

// vm_reset restarts the VM.
pub fn vm_reset(handle JS.Any) {
	JS.eval('globalThis.__vbrowser_vm_reset = (h) => h.restart()')
	JS.__vbrowser_vm_reset(handle)
}

// vm_destroy frees the VM.
pub fn vm_destroy(handle JS.Any) {
	JS.eval('globalThis.__vbrowser_vm_destroy = (h) => h.destroy()')
	JS.__vbrowser_vm_destroy(handle)
}

// vm_send_scancodes sends comma-separated keyboard scan codes.
pub fn vm_send_scancodes(handle JS.Any, codes string) {
	JS.eval('globalThis.__vbrowser_vm_keys = (h, codes) => h.keyboard_send_scancodes(codes.split(",").map(Number))')
	JS.__vbrowser_vm_keys(handle, codes)
}

// vm_send_serial writes text to the serial console.
pub fn vm_send_serial(handle JS.Any, text string) {
	JS.eval('globalThis.__vbrowser_vm_serial = (h, text) => h.serial0_send(text)')
	JS.__vbrowser_vm_serial(handle, text)
}

// vm_on_serial registers a callback for serial output bytes.
pub fn vm_on_serial(handle JS.Any, cb fn (string)) {
	JS.eval('globalThis.__vbrowser_vm_on_serial = (h, cb) => h.add_listener("serial0-output-byte", (byte) => cb(String.fromCharCode(byte)))')
	JS.__vbrowser_vm_on_serial(handle, cb)
}

// vm_save_state returns a promise resolving to the saved state.
pub fn vm_save_state(handle JS.Any) JS.Any {
	JS.eval('globalThis.__vbrowser_vm_save = (h) => h.save_state()')
	return JS.__vbrowser_vm_save(handle)
}

// vm_restore_state restores a previously saved state value.
pub fn vm_restore_state(handle JS.Any, state JS.Any) {
	JS.eval('globalThis.__vbrowser_vm_restore = (h, state) => h.restore_state(state)')
	JS.__vbrowser_vm_restore(handle, state)
}

// vm_restore_saved_state saves the VM and restores that snapshot, handling the
// browser promise internally.
pub fn vm_restore_saved_state(handle JS.Any) {
	JS.eval('globalThis.__vbrowser_vm_restore_saved = (h) => h.save_state().then((state) => h.restore_state(state))')
	JS.__vbrowser_vm_restore_saved(handle)
}

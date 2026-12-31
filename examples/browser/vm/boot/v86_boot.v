import browser.virtual

fn on_serial(text string) {
	print(text)
}

fn main() {
	if !virtual.vm_supported_for('x86') {
		println('v86 not loaded')
		return
	}
	handle := virtual.vm_create('screen', '{"architecture":"x86","backend":"v86","bios_url":"seabios.bin","vga_bios_url":"vgabios.bin","wasm_path":"v86.wasm","disk_url":"linux4.iso","disk_kind":"cdrom","memory_mb":128,"autostart":false}')
	virtual.vm_on_serial(handle, on_serial)
	virtual.vm_start(handle)
}

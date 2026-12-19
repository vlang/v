import browser.virtual

fn serial(text string) {
	println('serial: ${text}')
}

fn main() {
	supported := virtual.vm_supported()
	println('v86 loaded: ${supported}')
	handle := virtual.vm_create('screen', '{"bios_url":"bios.bin","vga_bios_url":"vga.bin","disk_url":"disk.img","disk_kind":"cdrom","memory_mb":64,"autostart":false}')
	virtual.vm_on_serial(handle, serial)
	virtual.vm_start(handle)
	virtual.vm_send_serial(handle, 'hello from V')
	virtual.vm_send_scancodes(handle, '30,31')
	virtual.vm_reset(handle)
	virtual.vm_restore_saved_state(handle)
	virtual.vm_stop(handle)
	virtual.vm_destroy(handle)
}

import browser.virtual

fn serial(text string) {
	println('serial: ${text}')
}

fn boot(label string, config string) {
	handle := virtual.vm_create('screen', config)
	virtual.vm_on_serial(handle, serial)
	virtual.vm_start(handle)
	virtual.vm_send_serial(handle, 'hello ${label}')
	virtual.vm_stop(handle)
	virtual.vm_destroy(handle)
}

fn main() {
	x86 := virtual.vm_supported_for('x86')
	amd64 := virtual.vm_supported_for('x86_64')
	arm64 := virtual.vm_supported_for('arm64')
	println('x86 backend: ${x86}')
	println('x86_64 backend: ${amd64}')
	println('arm64 backend: ${arm64}')
	boot('x86', '{"architecture":"x86","backend":"v86","bios_url":"bios.bin","vga_bios_url":"vga.bin","disk_url":"disk.img","memory_mb":64,"autostart":false}')
	boot('amd64', '{"architecture":"x86_64","backend":"qemu_wasm","kernel_url":"vmlinuz","initrd_url":"initrd","disk_url":"root.img","machine":"q35","memory_mb":512,"autostart":false}')
	boot('arm64', '{"architecture":"arm64","backend":"qemu_wasm","kernel_url":"vmlinuz","initrd_url":"initrd","disk_url":"root.img","machine":"virt","memory_mb":512,"autostart":false}')
}

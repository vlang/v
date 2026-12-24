import browser.virtual

fn on_serial(text string) {
	print(text)
}

fn main() {
	config := '{"architecture":"x86_64","backend":"qemu_wasm","machine":"pc","module_url":"./out.js","qemu_args":["-nographic","-M","pc","-m","1024M","-accel","tcg,tb-size=500","-L","/pack-rom/","-nic","none","-cdrom","/vinix.iso","-boot","d"],"memory_mb":1024,"autostart":false}'
	handle := virtual.vm_create('screen', config)
	virtual.vm_on_serial(handle, on_serial)
	virtual.vm_start(handle)
}

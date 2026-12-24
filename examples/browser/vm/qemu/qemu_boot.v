import browser.virtual

fn on_serial(text string) {
	print(text)
}

fn main() {
	mut config := '{"architecture":"x86_64","backend":"qemu_wasm","machine":"pc","module_url":"./out.js","qemu_args":["-nographic","-M","pc","-m","512M","-accel","tcg,tb-size=500","-L","/pack-rom/","-nic","none","-kernel","/pack-kernel/vmlinuz-virt","-initrd","/pack-initramfs/initramfs-virt","-append","console=ttyS0 root=/dev/vda noautodetect hostname=demo","-drive","id=test,file=/pack-rootfs/disk-rootfs.img,format=raw,if=none","-device","virtio-blk-pci,drive=test"],"memory_mb":512,"autostart":false}'
	$if arm64 ? {
		config = '{"architecture":"arm64","backend":"qemu_wasm","machine":"raspi3ap","module_url":"./out.js","qemu_args":["-nic","none","-M","raspi3ap","-nographic","-m","512M","-accel","tcg,tb-size=500","-smp","4","-dtb","/pack/bcm2710-rpi-3-b-plus.dtb","-kernel","/pack/kernel8.img","-drive","file=/pack/rootfs.bin,format=raw,if=sd","-append","earlycon=pl011,0x3f201000 console=ttyAMA0,115200 loglevel=6 initcall_blacklist=bcm2835_pm_driver_init root=/dev/mmcblk0 rootfstype=ext4 rootwait no_console_suspend"],"memory_mb":512,"autostart":false}'
	}
	handle := virtual.vm_create('screen', config)
	virtual.vm_on_serial(handle, on_serial)
	virtual.vm_start(handle)
}

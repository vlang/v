module virtual

// VmConfig describes the assets needed to boot a browser virtual machine.
// `architecture` is a string so the same value can cross the JS boundary:
// "x86", "x86_64", "arm", "arm64", or "riscv64".
pub struct VmConfig {
pub:
	architecture string = 'x86'
	backend      string = 'auto'
	machine      string
	bios_url     string
	vga_bios_url string
	wasm_path    string
	module_url   string
	cmdline      string
	kernel_url   string
	initrd_url   string
	disk_url     string
	qemu_args    []string
	disk_kind    string = 'cdrom'
	memory_mb    int    = 128
	autostart    bool
}

// VmState is the lifecycle state of the browser VM.
pub enum VmState {
	stopped
	starting
	running
	paused
}

// VmStatus is the control-plane view of a VM.
pub struct VmStatus {
pub mut:
	state VmState
}

// is_64_bit reports whether an architecture string is 64-bit.
pub fn is_64_bit(architecture string) bool {
	return architecture.to_lower() in ['x86_64', 'amd64', 'arm64', 'aarch64', 'riscv64']
}

// is_x86 reports whether an architecture is 32-bit x86.
pub fn is_x86(architecture string) bool {
	return architecture.to_lower() in ['x86', 'i386', 'i686', 'x86_32']
}

// backend_for_arch returns the default backend for an architecture. v86 is
// 32-bit x86 only; every other architecture needs a QEMU-WASM style backend.
pub fn backend_for_arch(architecture string) string {
	if is_x86(architecture) {
		return 'v86'
	}
	if is_64_bit(architecture) || architecture.to_lower() == 'arm' {
		return 'qemu_wasm'
	}
	return 'none'
}

// default_machine returns a sensible QEMU machine for the architecture.
pub fn default_machine(architecture string) string {
	arch := architecture.to_lower()
	if arch in ['arm', 'arm64', 'aarch64'] {
		return 'virt'
	}
	if arch in ['riscv64'] {
		return 'virt'
	}
	return 'q35'
}

// mark_running moves a starting VM into the running state.
pub fn (mut status VmStatus) mark_running() ! {
	if status.state != .starting {
		return error('vm: cannot run from ${status.state}')
	}
	status.state = .running
}

// mark_stopped moves a running or paused VM into the stopped state.
pub fn (mut status VmStatus) mark_stopped() ! {
	if status.state !in [.running, .paused, .starting] {
		return error('vm: cannot stop from ${status.state}')
	}
	status.state = .stopped
}

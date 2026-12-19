module virtual

// VmConfig describes the assets needed to boot an x86 virtual machine.
pub struct VmConfig {
pub:
	bios_url     string
	vga_bios_url string
	disk_url     string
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

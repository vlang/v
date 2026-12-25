module virtual

fn test_config_defaults() {
	config := VmConfig{}
	assert config.architecture == 'x86'
	assert config.backend == 'auto'
	assert config.wasm_path == ''
	assert config.module_url == ''
	assert config.cmdline == ''
	assert config.qemu_args.len == 0
	assert config.memory_mb == 128
	assert config.disk_kind == 'cdrom'
	assert !config.autostart
}

fn test_architecture_helpers() {
	assert is_64_bit('x86_64')
	assert is_64_bit('amd64')
	assert is_64_bit('arm64')
	assert is_64_bit('aarch64')
	assert !is_64_bit('x86')
	assert is_x86('i686')
	assert backend_for_arch('x86') == 'v86'
	assert backend_for_arch('x86_64') == 'qemu_wasm'
	assert backend_for_arch('arm') == 'qemu_wasm'
	assert backend_for_arch('arm64') == 'qemu_wasm'
	assert backend_for_arch('mips') == 'none'
	assert default_machine('arm64') == 'virt'
	assert default_machine('x86_64') == 'q35'
}

fn test_state_transitions() {
	mut status := VmStatus{
		state: .starting
	}
	status.mark_running()!
	assert status.state == .running
	status.mark_stopped()!
	assert status.state == .stopped
}

fn test_invalid_state_transition() {
	mut status := VmStatus{}
	if _ := status.mark_running() {
		assert false, 'running from stopped must fail'
	} else {
		assert err.msg().contains('cannot run')
	}
}

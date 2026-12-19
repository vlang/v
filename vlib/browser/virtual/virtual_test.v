module virtual

fn test_config_defaults() {
	config := VmConfig{}
	assert config.memory_mb == 128
	assert config.disk_kind == 'cdrom'
	assert !config.autostart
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

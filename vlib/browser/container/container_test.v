module container

fn test_container_lifecycle() {
	mut status := ContainerStatus{}
	assert status.state == .created
	status.start()!
	assert status.state == .running
	status.append_stdout('hello')
	status.append_stderr('warn')
	status.exit(0)!
	assert status.state == .exited
	assert status.exit_code == 0
	assert status.stdout == 'hello'
	assert status.stderr == 'warn'
}

fn test_container_stop() {
	mut status := ContainerStatus{}
	status.start()!
	status.stop()!
	assert status.state == .stopped
	assert status.signal == 15
}

fn test_invalid_transitions() {
	mut status := ContainerStatus{}
	if _ := status.exit(0) {
		assert false, 'exit from created must fail'
	} else {
		assert err.msg().contains('cannot exit')
	}
	status.start()!
	if _ := status.start() {
		assert false, 'double start must fail'
	} else {
		assert err.msg().contains('cannot start')
	}
}

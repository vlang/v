module container

// ContainerState is the lifecycle state of one container.
pub enum ContainerState {
	created
	running
	stopped
	exited
}

// ContainerSpec describes a WASI container to launch in the browser.
pub struct ContainerSpec {
pub:
	image       string
	args        []string
	env         map[string]string
	files       map[string]string
	working_dir string = '/'
}

// ContainerStatus is the control-plane view of a container.
pub struct ContainerStatus {
pub mut:
	state     ContainerState
	exit_code int
	signal    int
	stdout    string
	stderr    string
}

// start moves a created container into the running state.
pub fn (mut status ContainerStatus) start() ! {
	if status.state != .created {
		return error('container: cannot start from ${status.state}')
	}
	status.state = .running
}

// append_stdout records standard output.
pub fn (mut status ContainerStatus) append_stdout(chunk string) {
	status.stdout += chunk
}

// append_stderr records standard error.
pub fn (mut status ContainerStatus) append_stderr(chunk string) {
	status.stderr += chunk
}

// exit records a process exit.
pub fn (mut status ContainerStatus) exit(code int) ! {
	if status.state != .running {
		return error('container: cannot exit from ${status.state}')
	}
	status.state = .exited
	status.exit_code = code
}

// stop records an external stop.
pub fn (mut status ContainerStatus) stop() ! {
	if status.state != .running {
		return error('container: cannot stop from ${status.state}')
	}
	status.state = .stopped
	status.signal = 15
}

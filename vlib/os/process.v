module os

// - ProcessState.not_started - the process has not yet started
// - ProcessState.running - the process is currently running
// - ProcessState.stopped - the process was running, but was stopped temporarily
// - ProcessState.exited - the process has finished/exited
// - ProcessState.aborted - the process was terminated by a signal
// - ProcessState.closed - the process resources like opened file descriptors were freed/discarded, final state.
pub enum ProcessState {
	not_started
	running
	stopped
	exited
	aborted
	closed
}

@[heap]
pub struct Process {
pub mut:
	filename         string // the process's command file path
	pid              int    // the PID of the process
	code             int          = -1           // the exit code; on Windows this is a signed 32-bit value, so an exited child can also return -1
	status           ProcessState = .not_started // the current status of the process
	err              string   // if the process fails, contains the reason why
	args             []string // the arguments that the command takes
	work_folder      string   // the initial working folder of the process. When '', reuse the same folder as the parent process.
	env_is_custom    bool     // true, when the environment was customized with .set_environment
	env              []string // the environment with which the process was started  (list of 'var=val')
	use_stdio_ctl    bool     // when true, then you can use p.stdin_write(), p.stdout_slurp() and p.stderr_slurp()
	stdin_path       string   // when non-empty, use this file as the child process's standard input
	has_stdin_path   bool     // true after set_stdin_path is called
	use_pgroup       bool     // when true, the process will create a new process group, enabling .signal_pgkill()
	pgroup_fallback  bool     // Windows: use_pgroup was set but the child could not be put in a job object; .signal_pgkill() then reaches only the child itself and what shares its console group
	use_setsid       bool     // Unix: when true, the child calls setsid() before exec: it leads a new session and a new process group (so .signal_pgkill() works, as with use_pgroup), without a controlling terminal; before a .signal_pgkill() right after .run(), wait until the child is running (e.g. reads a ready line), as it creates the session itself. Ignored on Windows.
	stdio_fd         [3]int   // the stdio file descriptors for the child process, used only by the nix implementation
	wdata            voidptr  // the WProcess; used only by the windows implementation
	create_no_window bool     // sets a value indicating whether to start the process in a new window, The default is false; used only by the windows implementation
mut:
	expand_environment bool // Process arguments are literal, including environment references on Windows
	merge_stdio        bool // when true, redirect the child's stderr to its stdout pipe
	reaped             bool // the child's exit status has already been collected
}

// new_process - create a new process descriptor.
// Note: new does NOT start the new process.
// That is done because you may want to customize it first,
// by calling different set_ methods on it.
// In order to start it, call p.run() or p.wait()
// The filename and arguments are used literally, without shell or environment expansion.
pub fn new_process(filename string) &Process {
	return &Process{
		filename: filename
		stdio_fd: [-1, -1, -1]!
	}
}

// set_args - set the arguments for the new process.
// Pass literal arguments without shell quoting or escaping.
pub fn (mut p Process) set_args(pargs []string) {
	if p.status != .not_started {
		return
	}
	p.args = pargs
	return
}

// set_work_folder - set the initial working folder for the new process.
// If you do not set it, it will reuse the current working folder of the parent process.
// On Windows, a name after `\\?\` is taken as it is. A process can't start in a folder whose name
// ends in exactly one dot, or below one, so that is the same error as a missing folder.
pub fn (mut p Process) set_work_folder(path string) {
	if p.status != .not_started {
		return
	}
	p.work_folder = real_path_keep_prefix(path)
	return
}

// set_environment - set a custom environment variable mapping for the new process.
pub fn (mut p Process) set_environment(envs map[string]string) {
	if p.status != .not_started {
		return
	}
	p.env_is_custom = true
	p.env = []string{}
	for k, v in envs {
		p.env << '${k}=${v}'
	}
	return
}

// set_stdin_path configures the new process to inherit an open file as its
// standard input instead of creating a writable parent-side stdin pipe.
pub fn (mut p Process) set_stdin_path(path string) {
	if p.status != .not_started {
		return
	}
	p.stdin_path = path
	p.has_stdin_path = true
}

module os

// Darwin numbers differ from Linux for these signals. Keep the values in V
// so Signal remains available to the native and JavaScript backends as well.
const signal_bus = $if macos { 10 } $else { 7 }
const signal_usr1 = $if macos { 30 } $else { 10 }
const signal_usr2 = $if macos { 31 } $else { 12 }
const signal_stkflt = $if macos { -1 } $else { 16 }
const signal_chld = $if macos { 20 } $else { 17 }
const signal_cont = $if macos { 19 } $else { 18 }
const signal_stop = $if macos { 17 } $else { 19 }
const signal_tstp = $if macos { 18 } $else { 20 }
const signal_urg = $if macos { 16 } $else { 23 }
const signal_poll = $if macos { -2 } $else { 29 }
const signal_pwr = $if macos { -3 } $else { 30 }
const signal_sys = $if macos { 12 } $else { 31 }

// Signal enumerates POSIX signals and their integer codes.
// On macOS the codes follow Darwin; unsupported stkflt, poll, and pwr have
// negative values, so registering them fails instead of selecting another signal.
pub enum Signal {
	hup    = 1 // hangup
	int    = 2 // interrupt from keyboard
	quit   = 3 // quit from keyboard
	ill    = 4 // illegal instruction
	trap   = 5 // trace trap
	abrt   = 6 // abort
	bus    = signal_bus // bus error
	fpe    = 8 // floating point exception
	kill   = 9 // kill signal
	usr1   = signal_usr1 // user-defined signal 1
	segv   = 11 // segmentation violation
	usr2   = signal_usr2 // user-defined signal 2
	pipe   = 13 // write on a pipe with no one to read it
	alrm   = 14 // alarm clock
	term   = 15 // software termination signal
	stkflt = signal_stkflt // stack fault
	chld   = signal_chld // child process has stopped or exited
	cont   = signal_cont // continue executing, if stopped
	stop   = signal_stop // stop executing (cannot be caught or ignored)
	tstp   = signal_tstp // stop executing, can be caught and ignored
	ttin   = 21 // terminal input for background process
	ttou   = 22 // terminal output for background process
	urg    = signal_urg // urgent condition on socket
	xcpu   = 24 // CPU time limit exceeded
	xfsz   = 25 // file size limit exceeded
	vtalrm = 26 // virtual time alarm
	prof   = 27 // profiling timer alarm
	winch  = 28 // window size change
	poll   = signal_poll // pollable event occurred
	pwr    = signal_pwr // power failure
	sys    = signal_sys // bad system call
}

pub type SignalHandler = fn (Signal)

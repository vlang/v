module retrytty

#include <signal.h>
#include <unistd.h>

fn C.getpgrp() int
fn C.setpgid(pid int, pgid int) int
fn C.tcgetpgrp(fd int) int
fn C.tcsetpgrp(fd int, pgid int) int
fn C.signal(signal int, handler voidptr) voidptr
fn C.kill(pid int, signal int) int

// handoff gives the command's group terminal input only if retry owned it.
// Return the original group for restore, or zero if the terminal stayed put.
pub fn handoff(pid int) int {
	parent := C.getpgrp()
	if pid <= 0 || C.tcgetpgrp(0) != parent {
		return 0
	}
	// The child sets its group before exec. Cover the race with the parent.
	C.setpgid(pid, pid)
	if C.tcsetpgrp(0, pid) != 0 {
		return 0
	}
	// Resume a child that tried to read before the handoff and received SIGTTIN.
	C.kill(-pid, C.SIGCONT)
	return parent
}

// restore returns terminal input only if the command's group still owns it.
pub fn restore(pid int, parent int) {
	if parent > 0 && C.tcgetpgrp(0) == pid {
		// Taking the terminal back from the background would otherwise stop retry.
		previous := C.signal(C.SIGTTOU, C.SIG_IGN)
		C.tcsetpgrp(0, parent)
		C.signal(C.SIGTTOU, previous)
	}
}

module retrytty

#include <signal.h>
#include <sys/wait.h>
#include <unistd.h>

fn C.getpid() int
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

@[typedef]
struct C.siginfo_t {
	si_pid int
}

fn C.waitid(idtype int, id u32, info &C.siginfo_t, options int) int

// follow_stop suspends the retry job with its foreground child and hands
// the terminal back to the child when the shell resumes the job.
pub fn follow_stop(pid int, parent int) {
	$if linux || macos || freebsd || openbsd || netbsd || dragonfly || solaris {
		if parent <= 0 {
			return
		}
		// Consume only stop notifications. Process.wait must still collect exits.
		info := C.siginfo_t{}
		if C.waitid(C.P_PID, u32(pid), &info, C.WSTOPPED | C.WNOHANG) != 0 || info.si_pid != pid {
			return
		}
		restore(pid, parent)
		// The original group can include other processes. Suspend only retry.
		C.kill(C.getpid(), C.SIGTSTP)
		if C.tcgetpgrp(0) == parent {
			C.tcsetpgrp(0, pid)
		}
		C.kill(-pid, C.SIGCONT)
	}
}

module os

#include <signal.h>

fn test_signal_numbers_match_platform_constants() {
	$if linux || macos {
		assert int(Signal.hup) == C.SIGHUP
		assert int(Signal.int) == C.SIGINT
		assert int(Signal.quit) == C.SIGQUIT
		assert int(Signal.ill) == C.SIGILL
		assert int(Signal.trap) == C.SIGTRAP
		assert int(Signal.abrt) == C.SIGABRT
		assert int(Signal.bus) == C.SIGBUS
		assert int(Signal.fpe) == C.SIGFPE
		assert int(Signal.kill) == C.SIGKILL
		assert int(Signal.usr1) == C.SIGUSR1
		assert int(Signal.segv) == C.SIGSEGV
		assert int(Signal.usr2) == C.SIGUSR2
		assert int(Signal.pipe) == C.SIGPIPE
		assert int(Signal.alrm) == C.SIGALRM
		assert int(Signal.term) == C.SIGTERM
		assert int(Signal.chld) == C.SIGCHLD
		assert int(Signal.cont) == C.SIGCONT
		assert int(Signal.stop) == C.SIGSTOP
		assert int(Signal.tstp) == C.SIGTSTP
		assert int(Signal.ttin) == C.SIGTTIN
		assert int(Signal.ttou) == C.SIGTTOU
		assert int(Signal.urg) == C.SIGURG
		assert int(Signal.xcpu) == C.SIGXCPU
		assert int(Signal.xfsz) == C.SIGXFSZ
		assert int(Signal.vtalrm) == C.SIGVTALRM
		assert int(Signal.prof) == C.SIGPROF
		assert int(Signal.winch) == C.SIGWINCH
		assert int(Signal.sys) == C.SIGSYS
	}
}

fn unsupported_signal_handler(_signal Signal) {}

fn test_macos_unsupported_signals_cannot_select_another_signal() {
	$if macos {
		for signal in [Signal.stkflt, .poll, .pwr] {
			assert int(signal) < 0
			if _ := signal_opt(signal, unsupported_signal_handler) {
				assert false, 'unsupported signal ${signal} was registered'
			}
		}
	}
}

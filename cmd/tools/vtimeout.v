import os
import time
import flag
import strconv
import sync.stdatomic

struct Context {
mut:
	timeout  f64
	cmd_args []string
}

// term_pause is how long a command has between its SIGTERM, or on Windows a Ctrl-C or Ctrl-Break
// at the console, and the kill of everything it started. A command that is itself a `v timeout`
// passes the signal on in that time.
const term_pause = 50 * time.millisecond

// received_signal is the signal that note_signal was called with, or 0.
const received_signal = stdatomic.new_atomic(i64(0))

// tool_pid is the pid of `v timeout` itself.
const tool_pid = os.getpid()

// sigbreak is what Ctrl-Break sends on Windows.
const sigbreak = unsafe { os.Signal(21) }

// status_control_c_exit is the exit code of a program that Ctrl-C or Ctrl-Break ended on Windows.
const status_control_c_exit = -1073741510

// note_signal notes a signal for the main loop. A forked child has this handler too, until it
// executes the command. There it ends the child: a signal that is only noted would be lost with
// the child's copy of received_signal, and the command would start after all.
fn note_signal(sig os.Signal) {
	$if !windows {
		if os.getpid() != tool_pid {
			C._exit(128 + int(sig))
		}
	}
	received_signal.store(i64(sig))
}

// note_signals keeps the signals that would end this process for the main loop. A signal that
// is ignored already, as SIGHUP is under `nohup`, stays ignored, here and in the command.
// On Windows those are Ctrl-C and Ctrl-Break.
fn note_signals() {
	signals := $if windows { [os.Signal.int, sigbreak] } $else { [os.Signal.hup, .int, .quit, .term] }
	for sig in signals {
		previous := os.signal_opt(sig, note_signal) or { continue }
		if voidptr(previous) == voidptr(1) { // SIG_IGN
			os.signal_opt(sig, previous) or {}
		}
	}
}

// pass_on sends `sig` to the process group of the command. The command must not have been
// waited for yet: after that its pid can belong to another process.
// On Windows Ctrl-C is switched off in a new process group, so the command gets a Ctrl-Break for
// it; a Ctrl-Break at the console has reached it already. It gets time to act on that: what still
// runs when this process ends is killed with the job.
fn pass_on(p &os.Process, sig i64) {
	$if windows {
		if sig != i64(sigbreak) {
			C.GenerateConsoleCtrlEvent(C.CTRL_BREAK_EVENT, u32(p.pid))
		}
		time.sleep(term_pause)
	} $else {
		// The group is not there yet when the command has only just been forked.
		if C.kill(-p.pid, sig) != 0 {
			C.kill(p.pid, sig)
		}
	}
}

// end_by_signal ends this process by `sig` itself, not with an exit code, so that a waiting
// shell sees what it would have seen without the handler: a script stops at Ctrl-C.
@[noreturn]
fn end_by_signal(sig i64) {
	$if windows {
		exit(status_control_c_exit)
	} $else {
		os.signal_opt(unsafe { os.Signal(sig) }, unsafe { os.SignalHandler(voidptr(0)) }) or {} // SIG_DFL
		C.kill(os.getpid(), sig)
	}
	exit(128 + int(sig))
}

// end_command ends the command, and when it has a process group of its own, everything that it
// started. It must not ask whether the command has ended before the group is killed: asking
// collects an ended command, and signal_pgkill does nothing after that.
fn end_command(mut p os.Process) {
	$if !windows {
		p.signal_term()
		time.sleep(term_pause)
	}
	if p.use_pgroup {
		p.signal_pgkill()
	}
	p.signal_kill()
	p.wait()
}

fn main() {
	mut fp := flag.new_flag_parser(os.args[1..])
	fp.application('v timeout')
	fp.version('0.0.2')
	fp.description('Run a command with a time limit. When it passes, the command and everything it started (on Unix: everything in its process group) are ended, and the exit code is 124. Example: `v timeout 0.3 v run examples/hello_world.v`')
	fp.arguments_description('timeout_in_seconds CMD [ARGS]')
	fp.limit_free_args_to_at_least(2)!

	foreground := fp.bool('foreground', 0, false, 'Keep CMD in the foreground: on Unix it can read from the terminal then, on Windows it gets Ctrl-C itself. Only CMD itself is ended then, not what it started.')
	if fp.bool('help', `h`, false, 'Show this help screen.') {
		println(fp.usage())
		exit(0)
	}

	args := fp.finalize() or {
		eprintln('Argument error: ${err}')
		exit(125) // mimic the exit codes of `timeout` in coreutils
	}

	ctx := Context{
		timeout:  strconv.atof64(args[0]) or {
			eprintln('Invalid timeout: ${args[0]}')
			exit(125)
		}
		cmd_args: args[1..].clone()
	}

	mut cmd := ctx.cmd_args[0]
	if !os.exists(cmd) {
		cmd = os.find_abs_path_of_executable(cmd) or { cmd }
	}

	mut p := os.new_process(cmd)
	p.set_args(ctx.cmd_args[1..])
	// A group of its own on Unix, a job on Windows, so that the command can be ended together
	// with everything it started.
	p.use_pgroup = !foreground
	if p.use_pgroup {
		note_signals()
	}
	p.run()
	if p.err != '' {
		eprintln('Cannot execute: ${ctx.cmd_args.join(' ')}')
		exit(if os.exists(ctx.cmd_args[0]) { 126 } else { 127 })
	}

	limit := i64(ctx.timeout * time.second)
	started := time.new_stopwatch()
	for p.is_alive() {
		sig := received_signal.load()
		if sig != 0 {
			pass_on(p, sig)
			end_by_signal(sig)
		}
		if i64(started.elapsed()) >= limit {
			end_command(mut p)
			exit(124) // timeout
		}
		time.sleep(time.millisecond)
	}
	p.wait()
	sig := received_signal.load()
	if sig != 0 {
		end_by_signal(sig) // it came while the command was ending by itself
	}
	exit(p.code)
}

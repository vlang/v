import os
import time
import flag
import strconv
import sync.stdatomic

// for SIGTSTP and SIGCONT, which differ between Unix systems
#include <signal.h>

$if !windows {
	// for waitid
	#include <sys/wait.h>
}

@[typedef]
struct C.sigset_t {}

@[typedef]
struct C.siginfo_t {
	si_pid  i32
	si_code i32
}

fn C.waitid(idtype i32, id u32, info &C.siginfo_t, options i32) i32
fn C.execv(path &char, argv &&char) i32
fn C.sigfillset(set voidptr) i32
fn C.pthread_sigmask(how i32, const_set voidptr, oldset voidptr) i32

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

// stop_requested is 1 when note_stop was called, else 0.
const stop_requested = stdatomic.new_atomic(i64(0))

// command_pid is the pid of the command on Unix, from its start until forget_command, just before
// the command is collected, and 0 before and after that. The handler of a signal passes the
// signal on to it.
const command_pid = stdatomic.new_atomic(i64(0))

// command_group is the process group of the command on Unix when it has one of its own, until
// forget_command, else 0.
const command_group = stdatomic.new_atomic(i64(0))

// signal_passed is 1 once the signal handler has passed a signal on, else 0. A handler can run in
// another thread than main, and find no command yet; the main loop passes the signal on then.
const signal_passed = stdatomic.new_atomic(i64(0))

// tool_pid is the pid of `v timeout` itself.
const tool_pid = os.getpid()

// sigbreak is what Ctrl-Break sends on Windows.
const sigbreak = signal_of(21)

// status_control_c_exit is the exit code of a program that Ctrl-C or Ctrl-Break ended on Windows.
const status_control_c_exit = -1073741510

// command is the command that runs under the limit. It is a constant, so that
// exit_on_failed_start can see it; main is the only one that changes it.
const command = os.new_process('')

// note_signal notes a signal for the main loop, which ends this process by it. On Unix it passes
// the signal on first, at once, as GNU timeout does: a Ctrl-C at the terminal reaches a command
// in the same process group directly, and the copy passed on then comes before the command has
// acted on the first one, so that it acts once. The forked child has this handler too, until it
// executes the command. There it ends the child: a signal that is only noted would be lost with
// the child's copy of received_signal, and the command would start after all.
fn note_signal(sig os.Signal) {
	$if !windows {
		if os.getpid() != tool_pid {
			C._exit(128 + int(sig))
		}
		if pass_on_now(int(sig)) {
			signal_passed.store(1) // before received_signal, which the main loop reads first
		}
	}
	received_signal.store(i64(sig))
}

// pass_on_now sends `sig` and then SIGCONT to the command, or to its process group when it has
// one of its own, so that a stopped command can act on `sig`, as with GNU timeout. It runs in a
// signal handler, so it only calls kill. A command that ignores `sig` goes on, also when this
// process has ended; so when the command is a second `v timeout`, the outer limit does not end a
// command of the inner one that ignores SIGTERM, as the outer group kill does not reach the inner
// group. An ended command that has not been collected keeps its pid and the number of its group,
// so they get them then too; once forget_command has run, before it is collected, nothing does.
// It returns whether there was a command to send them to.
fn pass_on_now(sig int) bool {
	$if !windows {
		pid := int(command_pid.load())
		group := int(command_group.load())
		send_to_command(pid, group, sig)
		send_to_command(pid, group, C.SIGCONT)
		return pid != 0 || group != 0
	}
	return false
}

// send_to_command sends `sig` to process group `group` when it is not 0, else to `pid` when that
// is not 0. When the send to the group fails, `pid` gets it, when it is not 0.
fn send_to_command(pid int, group int, sig int) {
	$if !windows {
		if group != 0 {
			if C.kill(-group, sig) != 0 && pid != 0 {
				C.kill(pid, sig)
			}
		} else if pid != 0 {
			C.kill(pid, sig)
		}
	}
}

// note_stop records SIGTSTP for the main loop. The child restores the default action before
// unblocking signals, so a stop forwarded before exec takes effect there too.
fn note_stop(_ os.Signal) {
	stop_requested.store(1)
}

// note_signals keeps the signals that would end this process for the main loop, and on Unix
// SIGTSTP when `with_stop` is set. On Windows those are Ctrl-C and Ctrl-Break.
// It returns whether the SIGTSTP handler was installed.
fn note_signals(with_stop bool) bool {
	signals := $if windows { [os.Signal.int, sigbreak] } $else { [os.Signal.hup, .int, .quit, .term] }
	for sig in signals {
		catch(sig, note_signal)
	}
	$if !windows {
		if with_stop {
			return catch(signal_of(C.SIGTSTP), note_stop)
		}
	}
	return false
}

// signal_of returns the system's signal number `n` as an os.Signal. V turns a number into an
// enum only inside unsafe.
fn signal_of(n int) os.Signal {
	return unsafe { os.Signal(n) }
}

// set_default gives `sig` the default action of the system again (SIG_DFL). The os module has no
// name for that handler, a null pointer.
fn set_default(sig os.Signal) {
	os.signal_opt(sig, os.SignalHandler(voidptr(0))) or {}
}

// catch reports whether it installed `handler` for `sig`. A signal that is ignored already,
// as SIGHUP is under `nohup`, stays ignored here and in the command.
fn catch(sig os.Signal, handler os.SignalHandler) bool {
	previous := os.signal_opt(sig, handler) or { return false }
	if voidptr(previous) == voidptr(C.SIG_IGN) {
		os.signal_opt(sig, previous) or {}
		return false
	}
	return true
}

// pass_on passes Ctrl-C or Ctrl-Break on to the command on Windows, where the command is not
// collected before this, and is always in a group of its own. Ctrl-C is switched off in a new
// process group, so the command gets a Ctrl-Break for it; a Ctrl-Break at the console has reached
// it already. It gets time to act on that: what still runs when this process ends is killed with
// the job. A Ctrl-Break that was sent to the group of this process only, as an outer `v timeout`
// does at Ctrl-C, looks the same here but has not reached the command, which then ends without
// acting on it. On Unix the signal handler passes signals on; this does it only when the handler
// ran in another thread than main before there was a command (see signal_passed).
fn pass_on(p &os.Process, sig i64) {
	$if windows {
		if sig != i64(sigbreak) {
			C.GenerateConsoleCtrlEvent(C.CTRL_BREAK_EVENT, u32(p.pid))
		}
		time.sleep(term_pause)
	} $else {
		if signal_passed.load() == 0 {
			pass_on_now(int(sig))
		}
	}
}

// signal_group sends `sig` to the process group of the command, or to the command when the group is
// not there yet: the command has only just been forked then.
fn signal_group(p &os.Process, sig int) {
	$if !windows {
		if C.kill(-p.pid, sig) != 0 {
			C.kill(p.pid, sig)
		}
	}
}

// stop_with stops the process group of the command and then this process, as Ctrl-Z stops a job,
// and continues the group when this process is continued. The command must not have been waited
// for yet.
fn stop_with(p &os.Process) {
	$if !windows {
		signal_group(p, C.SIGTSTP)
		set_default(signal_of(C.SIGTSTP))
		C.kill(os.getpid(), C.SIGTSTP)
		catch(signal_of(C.SIGTSTP), note_stop)
		signal_group(p, C.SIGCONT)
	}
}

// end_by_signal ends this process by `sig` itself, not with an exit code, so that a waiting
// shell sees what it would have seen without the handler: a script stops at Ctrl-C.
@[noreturn]
fn end_by_signal(sig i64) {
	$if windows {
		exit(status_control_c_exit)
	} $else {
		set_default(signal_of(int(sig)))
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
		C.kill(p.pid, C.SIGCONT) // a stopped command can act on the SIGTERM, as with GNU timeout
		time.sleep(term_pause)
	}
	if p.use_pgroup {
		p.signal_pgkill()
	}
	p.signal_kill()
	forget_command() // the command is collected next
	p.wait()
}

// failed_start_code returns the exit code for a command that cannot be started on Windows, the
// same as `timeout` in coreutils: 126 when there is something with that name, and 127 when there
// is not. The system looks in the current folder first.
fn failed_start_code(name string) int {
	if name == '' {
		return 127
	}
	mut paths := [name]
	in_path := !name.contains(os.path_separator)
	if in_path {
		for folder in os.getenv('PATH').split(os.path_delimiter) {
			paths << os.join_path_single(folder, name)
		}
	}
	for path in paths {
		if _ := os.stat(path) {
			return 126
		} else {
			// Any other error, like that of a folder that may not be searched, is no proof that
			// nothing is there. In PATH a file in the place of a folder is passed over.
			if err.code() != C.ENOENT && !(in_path && err.code() == C.ENOTDIR) {
				return 126
			}
		}
	}
	return 127
}

// exit_on_failed_start replaces the exit code 1 of os.Process.run, which on Windows ends this
// process itself when the command cannot be started, after it has printed the reason.
fn exit_on_failed_start() {
	if command.status == .not_started {
		C._exit(failed_start_code(command.filename))
	}
}

// start_command starts `args` on Unix as GNU timeout does, and makes `p` stand for it. It forks,
// and the child, in a process group of its own when `p.use_pgroup` is set, executes args[0], which
// execvp looks for in PATH when it has no slash. When that fails, the child prints what it could
// not execute and exits with 127 when there was nothing to execute (ENOENT), else with 126. A file
// without `#!` runs with sh, as POSIX defines for execvp; musl's execvp gives ENOEXEC instead, and
// the child then starts sh itself, with the path that os.find_abs_path_of_executable finds. All
// signals are blocked from before the fork until command_pid is set, so that the handler of one
// that came meanwhile passes it on (or the main loop, see signal_passed). The child unblocks them
// as it starts, and has the handler until it executes the command, which ends it at such a signal.
// A signal that came before the block ends this process before the fork: there was no command
// yet to pass it on to.
fn start_command(mut p os.Process, args []string, reset_stop bool) {
	$if !windows {
		// The child gets everything it needs from here: after the fork it may only call functions
		// that are safe in a signal handler, and must not allocate.
		kept := args.map(it.clone())
		mut argv := kept.map(&char(it.str))
		argv << unsafe { &char(nil) } // the null pointer that ends the list; V makes nil only in unsafe
		script := if args[0].contains('/') {
			args[0]
		} else {
			os.find_abs_path_of_executable(args[0]) or { args[0] }
		}
		mut sh_kept := ['/bin/sh', script]
		sh_kept << kept[1..]
		mut sh_argv := sh_kept.map(&char(it.str))
		sh_argv << unsafe { &char(nil) } // the same
		message := 'Cannot execute: ${args.join(' ')}\n'
		group := p.use_pgroup
		all, old := C.sigset_t{}, C.sigset_t{}
		C.sigfillset(&all)
		C.pthread_sigmask(C.SIG_BLOCK, &all, &old)
		// A signal that came before the block found no command to pass it on to: none is started.
		sig := received_signal.load()
		if sig != 0 {
			C.pthread_sigmask(C.SIG_SETMASK, &old, unsafe { nil }) // no old mask wanted; nil only in unsafe
			end_by_signal(sig)
		}
		pid := C.fork()
		if pid == 0 {
			if group {
				C.setpgid(0, 0)
			}
			// A forwarded SIGTSTP may already be pending. Preserve an inherited SIG_IGN.
			if reset_stop {
				// After fork, reset the disposition directly without allocating.
				unsafe { C.signal(C.SIGTSTP, C.SIG_DFL) }
			}
			C.pthread_sigmask(C.SIG_SETMASK, &old, unsafe { nil }) // no old mask wanted; nil only in unsafe
			C.execvp(argv[0], argv.data)
			if C.errno == C.ENOEXEC {
				C.execv(sh_argv[0], sh_argv.data)
			}
			code := if C.errno == C.ENOENT { 127 } else { 126 }
			C.write(2, message.str, uint(message.len))
			C._exit(code)
		}
		if pid > 0 {
			if group {
				C.setpgid(pid, pid) // so that it is there before command_group says so
				command_group.store(pid)
			}
			command_pid.store(pid)
			p.pid = pid
			p.status = .running
		}
		C.pthread_sigmask(C.SIG_SETMASK, &old, unsafe { nil }) // no old mask wanted; nil only in unsafe
		if pid < 0 {
			eprintln('Cannot start: ${args.join(' ')}: ${os.posix_get_error_msg(C.errno)}')
			exit(125) // as GNU timeout does when fork fails
		}
	}
}

// forget_command makes command_pid and command_group 0, so that the signal handler sends nothing
// from then on. It must come before the command is collected: after that its pid, and the number
// of its process group once no process is left in it, can belong to another process.
fn forget_command() {
	command_group.store(0)
	command_pid.store(0)
}

// command_is_alive reports whether the command still runs. On Unix it looks with waitid and
// WNOWAIT, which leaves an ended command to be collected later, by p.wait() after
// forget_command: until then its pid and the number of its process group stay its own, so a
// signal that comes as it ends can still be passed on to what it started. Only when waitid
// fails does it ask p.is_alive(), which collects an ended command; forget_command follows then, as
// the command is gone. Until then a signal is passed on, as without the fallback; a signal between
// the collection and forget_command can reach a process that took over the pid; only this fallback
// leaves that gap.
fn command_is_alive(mut p os.Process) bool {
	$if windows {
		return p.is_alive()
	} $else {
		for {
			mut info := C.siginfo_t{}
			if C.waitid(C.P_PID, u32(p.pid), &info, C.WEXITED | C.WNOHANG | C.WNOWAIT) == 0 {
				// macOS reports a stopped command here too, though WSTOPPED is not set
				if info.si_pid == 0 || (info.si_code != C.CLD_EXITED && info.si_code != C.CLD_KILLED
					&& info.si_code != C.CLD_DUMPED) {
					return true
				}
				return false
			}
			if C.errno != C.EINTR {
				break
			}
		}
		alive := p.is_alive()
		if !alive {
			forget_command()
		}
		return alive
	}
}

fn main() {
	mut fp := flag.new_flag_parser(os.args[1..])
	fp.stop_on_first_non_flag()
	fp.application('v timeout')
	fp.version('0.0.2')
	fp.description('Run a command with a time limit. When it passes, the command and everything it started (on Unix: everything in its process group) are ended, and the exit code is 124. It is 127 when the command is not found, and 126 when it is not executable. Example: `v timeout 0.3 v run examples/hello_world.v`')
	fp.arguments_description('timeout_in_seconds [--] CMD [ARGS]')
	fp.limit_free_args_to_at_least(2)!

	foreground := fp.bool('foreground', 0, false, 'Keep CMD in the foreground: on Unix it can read from the terminal and change its settings then, on Windows it gets Ctrl-C itself. Only CMD itself is ended then, not what it started. On Unix a signal that `v timeout` gets is passed on to CMD then, as without the option. Put this option before the timeout.')
	if fp.bool('help', `h`, false, 'Show this help screen.') {
		println(fp.usage())
		exit(0)
	}

	args := fp.finalize() or {
		eprintln('Argument error: ${err}')
		exit(125) // mimic the exit codes of `timeout` in coreutils
	}

	// An explicit separator may follow the duration. Later separators belong to CMD.
	start := if args[1] == '--' { 2 } else { 1 }
	if start >= args.len {
		eprintln('Argument error: missing command')
		exit(125)
	}
	ctx := Context{
		timeout:  strconv.atof64(args[0]) or {
			eprintln('Invalid timeout: ${args[0]}')
			exit(125)
		}
		cmd_args: args[start..].clone()
	}

	mut p := command // set up and run only here
	// A group of its own on Unix, a job on Windows, so that the command can be ended together
	// with everything it started.
	p.use_pgroup = !foreground
	$if windows {
		mut cmd := ctx.cmd_args[0]
		if !os.exists(cmd) {
			cmd = os.find_abs_path_of_executable(cmd) or { cmd }
		}
		at_exit(exit_on_failed_start) or {}
		p.filename = cmd
		p.set_args(ctx.cmd_args[1..])
		// With --foreground the command shares the console group, and gets Ctrl-C itself.
		if p.use_pgroup {
			note_signals(false)
		}
		p.run()
	} $else {
		// An ignored SIGCHLD would make the exit code of the command unknown. GNU timeout sets the
		// default action too, which the command then has as well.
		set_default(signal_of(C.SIGCHLD))
		// With --foreground a Ctrl-Z at the terminal stops the command itself.
		reset_stop := note_signals(p.use_pgroup)
		start_command(mut p, ctx.cmd_args, reset_stop)
	}
	limit := i64(ctx.timeout * time.second)
	started := time.new_stopwatch()
	for command_is_alive(mut p) {
		sig := received_signal.load()
		if sig != 0 {
			pass_on(p, sig)
			end_by_signal(sig)
		}
		if stop_requested.load() != 0 {
			stop_requested.store(0)
			stop_with(p)
		}
		if i64(started.elapsed()) >= limit {
			end_command(mut p)
			exit(124) // timeout
		}
		time.sleep(time.millisecond)
	}
	// The command has ended by itself, and on Unix it has not been collected yet. A signal that came
	// as it ended still goes to what the command started, on Unix from the handler, to the group.
	// After forget_command nothing is sent any more. On Windows that has to come before p.wait(),
	// which releases the job: what runs in it is then no longer killed when this process ends.
	// Windows runs the handler of a key in a thread of its own, which can start after the command
	// that the same key ended is gone: it gets term_pause to do so.
	$if windows {
		if p.use_pgroup {
			time.sleep(term_pause)
		}
	}
	mut sig := received_signal.load()
	if sig != 0 {
		pass_on(p, sig)
		end_by_signal(sig)
	}
	forget_command()
	p.wait()
	sig = received_signal.load()
	if sig != 0 {
		end_by_signal(sig) // it came after the look above
	}
	exit(p.code)
}

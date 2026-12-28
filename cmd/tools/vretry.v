import os
import time
import flag
import sync.stdatomic
import retrytty

struct Context {
mut:
	show_help bool
	timeout   time.Duration
	delay     time.Duration
	retries   int
}

// seconds_to_duration converts a fractional number of seconds, as given on the
// command line, to a Duration. The scaling is done in floating point so that a
// value like `--delay 0.5` keeps its sub-second part.
fn seconds_to_duration(seconds f64) time.Duration {
	return time.Duration(i64(seconds * f64(time.second)))
}

const interrupted = stdatomic.new_atomic(i64(0))

fn note_interrupt(sig os.Signal) {
	interrupted.store(i64(sig))
}

@[noreturn]
fn timeout_reached(timeout time.Duration) {
	eprintln('error: exceeded maximum timeout (${timeout.seconds()}s)!')
	exit(1)
}

fn run_attempt(args []string, started time.StopWatch, timeout time.Duration) int {
	if args.len == 0 {
		return -1
	}
	filename := os.find_abs_path_of_executable(args[0]) or { return -1 }
	mut child := os.new_process(filename)
	child.set_args(args[1..])
	child.use_pgroup = true
	// Ctrl+C can reach retry instead of the command when stdin is redirected.
	previous := os.signal_opt(.int, note_interrupt) or { return -1 }
	if voidptr(previous) == voidptr(1) {
		os.signal_opt(.int, previous) or {}
	}
	child.run()
	terminal := retrytty.handoff(child.pid)
	mut timed_out := false
	for child.is_alive() {
		if interrupted.load() != 0 || started.elapsed() >= timeout {
			child.signal_pgkill()
			child.signal_kill()
			timed_out = true
			break
		}
		retrytty.follow_stop(child.pid, terminal)
		time.sleep(time.millisecond)
	}
	child.wait()
	retrytty.restore(child.pid, terminal)
	child.close()
	os.signal_opt(.int, previous) or {}
	if interrupted.load() != 0 || (terminal > 0 && child.code == 130) {
		exit(130)
	}
	if timed_out {
		timeout_reached(timeout)
	}
	return child.code
}

fn main() {
	mut context := Context{}
	args := os.args[1..]
	// dump(args)
	mut fp := flag.new_flag_parser(args)
	fp.stop_on_first_non_flag('--timeout', '-t', '--delay', '-d', '--retries', '-r')
	fp.application('v retry')
	fp.version('0.0.1')
	fp.description('Run the command CMD in a loop, until it succeeds, or until a predetermined amount of seconds pass.')
	fp.arguments_description('CMD')
	fp.limit_free_args_to_at_least(1)!
	context.show_help = fp.bool('help', `h`, false, 'Show this help screen.')
	context.timeout = seconds_to_duration(fp.float('timeout', `t`, 900.0,
		'Timeout in seconds (for all retries). Default: 900.0 seconds (15 minutes).'))
	context.delay = seconds_to_duration(fp.float('delay', `d`, 1.0,
		'Delay between each retry in seconds. Default: 1.0 second.'))
	context.retries = fp.int('retries', `r`, 10, 'Maximum number of attempts. Minimum: 1. Default: 10.')
	if context.show_help {
		println(fp.usage())
		exit(0)
	}
	command_args := fp.finalize() or {
		eprintln('error: ${err}')
		exit(1)
	}
	if context.retries < 1 {
		eprintln('error: --retries must be at least 1')
		exit(1)
	}
	// Vector-form commands retain their literal arguments. The string form explicitly
	// requests shell syntax and is passed to the selected shell unchanged.
	cmd := if fp.idx_dashdash < 0 { command_args.clone().join(' ') } else { '' }

	started := time.new_stopwatch()
	mut res := 0
	for i in 0 .. context.retries {
		if started.elapsed() >= context.timeout {
			timeout_reached(context.timeout)
		}
		res = run_attempt(if fp.idx_dashdash >= 0 {
			command_args.clone()
		} else if os.user_os() == 'windows' {
			['cmd.exe', '/d', '/s', '/c', cmd.clone()]
		} else {
			['sh', '-c', cmd.clone()]
		}, started, context.timeout)
		if res == 0 {
			break
		}
		if i == context.retries - 1 {
			eprintln('error: exceeded maximum number of retries (${context.retries})!')
			exit(res)
		}
		remaining := context.timeout - started.elapsed()
		if remaining > 0 {
			time.sleep(if context.delay < remaining { context.delay } else { remaining })
		}
	}
	exit(res)
}

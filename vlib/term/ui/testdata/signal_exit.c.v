module main

// Used by signal_exit_test.v: starts a term.ui app, which then either exits
// normally or delivers a signal to itself, so the test can check how it ends.
import os
import term.ui as tui

#include <signal.h>

fn C.raise(i32) i32

struct App {
mut:
	// Assigned in `main()` via `tui.init` before `run()` starts.
	tui    &tui.Context = unsafe { nil }
	frames int
}

fn frame(x voidptr) {
	// `user_data` is always `&App` passed to `tui.init` in `main()`.
	mut app := unsafe { &App(x) }
	app.frames++
	if app.frames < 2 {
		return
	}
	sig := match os.args[1] {
		'hup' { int(C.SIGHUP) }
		'int' { int(C.SIGINT) }
		'term' { int(C.SIGTERM) }
		'urg' { int(C.SIGURG) }
		'tstp', 'suspend' { int(C.SIGTSTP) }
		'cont' { int(C.SIGCONT) }
		else { exit(7) }
	}
	println('raise ${sig}')
	flush_stdout()
	C.raise(i32(sig))
	// only reached when the signal does not end the program
	if os.args[1] == 'cont' {
		C.raise(i32(sig))
	}
	exit(5)
}

fn cleanup(_ voidptr) {
	println('cleanup')
	flush_stdout()
}

fn main() {
	mut app := &App{}
	mut cfg := tui.Config{
		user_data:        app
		frame_fn:         frame
		cleanup_fn:       cleanup
		skip_init_checks: true
		frame_rate:       60
	}
	if os.args.len > 1 && os.args[1] == 'urg' {
		cfg = tui.Config{
			user_data:        app
			frame_fn:         frame
			cleanup_fn:       cleanup
			skip_init_checks: true
			frame_rate:       60
			reset:            [.urg]
		}
	} else if os.args.len > 1 && os.args[1] == 'tstp' {
		cfg = tui.Config{
			user_data:        app
			frame_fn:         frame
			cleanup_fn:       cleanup
			skip_init_checks: true
			frame_rate:       60
			reset:            [.tstp]
		}
	}
	app.tui = tui.init(cfg)
	app.tui.run()!
}

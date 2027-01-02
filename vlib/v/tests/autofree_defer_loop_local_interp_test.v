// vtest vflags: -autofree -gc none
// A loop-local string read by `defer(fn)` is freed after the deferred block runs at
// function exit, not at the end of its loop body.
fn collect_loop_locals(mut out []string) {
	for i in 0 .. 2 {
		s := 's${i}'
		defer(fn) {
			out << s
		}
	}
}

fn collect_with_break_and_continue(mut out []string) {
	for i in 0 .. 4 {
		s := 's${i}'
		defer(fn) {
			out << s
		}
		if i == 0 {
			continue
		}
		if i == 2 {
			break
		}
	}
}

fn test_autofree_defer_reads_loop_local_interpolation() {
	mut loop_out := []string{}
	collect_loop_locals(mut loop_out)
	assert loop_out == ['s1', 's1']
	mut branch_out := []string{}
	collect_with_break_and_continue(mut branch_out)
	assert branch_out == ['s2', 's2', 's2']
}

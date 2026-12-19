module c

import os

// A program that calls `recover()` gives each `defer` a panic landing pad
// with its own copy of the deferred block. That copy must take no cleanup
// slots, or every later block's frees land in an earlier block.
fn test_autofree_defer_landing_pad_keeps_later_block_frees() ! {
	dir := os.join_path(os.vtmp_dir(), 'autofree_landing_pad_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn guarded() {
	defer {
		if msg := recover() {
			println("recovered \${msg}")
		}
	}
}

fn run(n int, tx ?chan int) int {
	mut landed := false
	defer {
		if !landed {
			if ch := tx {
				ch <- 0
			}
		}
	}
	mut total := 0
	if n > 1 {
		label := "x".repeat(n)
		total += label.len
	}
	landed = true
	return total
}

fn main() {
	guarded()
	ch := chan int{cap: 1}
	println(run(3, ch))
}
')!
	exe := os.join_path(dir, 'main')
	build := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3'
}

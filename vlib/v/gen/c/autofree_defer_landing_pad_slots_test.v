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

fn loops(n int) int {
	defer {
		for i in 0 .. 4 {
			s := "y".repeat(i)
			if i == 2 {
				break
			}
			if i == 0 {
				continue
			}
			println(s.len)
		}
	}
	mut total := 0
	for j in 0 .. 3 {
		w := "w".repeat(j)
		if j == 1 {
			continue
		}
		total += w.len
	}
	z := "z".repeat(n)
	println(z)
	return total + n
}

fn main() {
	guarded()
	ch := chan int{cap: 1}
	println(run(3, ch))
	println(loops(3))
}
')!
	exe := os.join_path(dir, 'main')
	for cc in ['', 'cc'] {
		mut args := [@VEXE, '-nocache', '-autofree', '-gc', 'none']
		if cc != '' {
			args << ['-cc', cc]
		}
		args << ['-o', exe, source]
		build := os.exec(args)
		assert build.exit_code == 0, build.output
		run := os.exec([exe])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '3\nzzz\n1\n5'
	}
}

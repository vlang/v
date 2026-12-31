// Run by vlib/builtin/gc_two_copies_vgc_test.v, with the path of the library.
import dl
import os
import time

#include <signal.h>

type LibFn = fn () int

struct Node {
	v int
}

fn (f LibFn) lost() int {
	return 1000 - f()
}

fn allocate_and_collect(f LibFn, in_library bool) int {
	mut nodes := []&Node{}
	for k in 0 .. 200 {
		nodes << &Node{k}
	}
	mut lost := 0
	if in_library {
		lost += f.lost()
	} else {
		gc_collect()
	}
	for k, node in nodes {
		if node.v != k {
			lost++
		}
	}
	return lost
}

fn worker(f LibFn, n int) int {
	mut lost := 0
	for i in 0 .. 60 {
		lost += allocate_and_collect(f, (i + n) % 2 == 0)
	}
	return lost
}

fn sleeper(stop &bool) {
	for unsafe { !*stop } {
		time.sleep(time.millisecond)
	}
}

fn main() {
	unbuffer_stdout()
	mut stop := false
	t := spawn sleeper(&stop)
	h := dl.open_opt(os.args[1], dl.rtld_now)!
	f := LibFn(dl.sym_opt(h, 'lib_work')!)
	println('one thread: lost ${allocate_and_collect(f, true) + allocate_and_collect(f, false)}')
	mut threads := []thread int{}
	for n in 0 .. 6 {
		threads << spawn worker(f, n)
	}
	mut lost := 0
	for w in threads {
		lost += w.wait()
	}
	println('six threads: lost ${lost}')
	$if windows {
		// Windows calls the thread exit callback of a library that is gone when the program ends.
	} $else {
		dl.close(h)
	}
	$if linux {
		// The second signal that vgc takes. The handler of a closed library must not stay.
		// SAFETY: vgc is the only user of this signal here, and no other thread sets signals now.
		old := unsafe { voidptr(C.signal(C.SIGXCPU, C.SIG_IGN)) }
		if uint(old) > 1 {
			println('the closed library still has a signal handler')
		}
	}
	$if !windows {
		// The library's copy of vgc asked the system to call it at a fork.
		pid := C.fork()
		if pid == 0 {
			C._exit(7)
		}
		mut status := i32(-1)
		if C.waitpid(pid, &status, 0) != pid || (status >> 8) != 7 {
			println('a fork after the library was closed failed: ${status}')
		}
	}
	for _ in 0 .. 3 {
		gc_collect()
	}
	println('end')
	stop = true
	t.wait()
	unsafe { C._exit(0) }
}

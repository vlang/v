module main

import os

fn test_return_defers_share_cleanup_without_changing_order() ! {
	dir := os.join_path(os.vtmp_dir(), 'shared_return_defer_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn choose(a int) int {
	mut tmp := []u32{cap: 4}
	defer { unsafe { tmp.free() } }
	if a == 1 { return 1 }
	if a == 2 { return 2 }
	if a == 3 { return 3 }
	return 0
}

fn track(a int, mut log []int) int {
	defer { log << 1 }
	if a == 0 { return log.len }
	defer { log << 2 }
	if a == 1 { return log.len }
	if a == 2 {
		defer { log << 3 }
		return log.len
	}
	log << 4
	return log.len
}

fn finish(a int, mut log []int) {
	defer { log << 5 }
	if a == 0 { return }
	if a == 1 { return }
	log << 6
}

fn main() {
	for i in 0 .. 4 {
		assert choose(i) == i
		mut log := []int{}
		assert track(i, mut log) == if i == 3 { 1 } else { 0 }
		finish(i, mut log)
		println(log)
	}
}
')!
	code := os.join_path(dir, 'main.c')
	build := os.exec([@VEXE, '-prod', '-gc', 'none', '-printfn', 'choose', '-o', code, source])
	assert build.exit_code == 0, build.output
	body := build.output
	assert body.count('array__free(&tmp)') == 1, body
	run := os.exec([@VEXE, '-gc', 'none', 'run', source])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['[1, 5]', '[2, 1, 5]', '[3, 2, 1, 6, 5]',
		'[4, 2, 1, 6, 5]']
}

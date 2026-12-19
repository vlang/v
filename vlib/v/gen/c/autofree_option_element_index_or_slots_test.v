module c

import os

// Indexing an array of options with an `or` block emitted the block twice,
// once for an index out of range and once for an empty element, plus two
// synthetic blocks. Each took a cleanup slot where the checker records one,
// so the frees of later blocks landed in blocks that do not declare them.
fn test_autofree_option_element_index_or_keeps_later_block_frees() ! {
	dir := os.join_path(os.vtmp_dir(), 'autofree_option_index_or_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn total(vals []?f64, n int) f64 {
	mut sum := 0.0
	for i in 0 .. n {
		v := vals[i] or { 0.5 }
		sum += v
	}
	mut out := 0.0
	if sum > 1.0 {
		label := "x".repeat(int(sum))
		out = label.len
	}
	if out > 0 {
		out += 1
	}
	return out
}

fn main() {
	vals := [?f64(1.0), none, ?f64(2.0)]
	println(total(vals, 5))
}
')!
	exe := os.join_path(dir, 'main')
	build := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5.0'
}

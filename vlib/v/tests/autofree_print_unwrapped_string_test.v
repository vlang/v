import os

// `println(f()!)` and `println(f() or { '' })` print a string that `f()` makes
// fresh (or a literal), and print only reads it, so it is freed after the
// call, as `println(n.str())` is.
const autofree_print_unwrapped_source = "fn num(n int) !string {
	if n < 0 {
		return error('neg')
	}
	return n.str()
}

fn propagated() ! {
	println(num(100)!)
}

fn main() {
	eprintln('BEGIN propagated')
	propagated() or { panic(err) }
	eprintln('END propagated')
	eprintln('BEGIN or_block')
	println(num(200) or { '' })
	eprintln('END or_block')
	eprintln('BEGIN or_block_error')
	println(num(-1) or { 'none' })
	eprintln('END or_block_error')
}
"

fn test_autofree_frees_printed_unwrapped_string() {
	root := os.join_path(os.vtmp_dir(), 'autofree_print_unwrapped_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_print_unwrapped_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('100\n'), out.output
	assert out.output.contains('200\n'), out.output
	assert out.output.contains('none\n'), out.output
	for region in ['propagated', 'or_block'] {
		assert out.output.contains('BEGIN ${region}\n'), out.output
		assert out.output.contains('END ${region}\n'), out.output
		trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
		assert trace.count('free ptr:') == 1, '${region}: ${out.output}'
	}
}

import os

const autofree_propagation_fresh_string_source = r"struct Holder {
mut:
	pos int
}

fn (mut h Holder) word(i int) !string {
	return 'w'.repeat(i + 1)
}

fn (mut h Holder) check(i int) ! {
	if i % 2 == 0 {
		return error('even')
	}
}

fn (mut h Holder) parse(i int) !int {
	field := h.word(i)!
	h.check(i)!
	return field.len
}

fn (mut h Holder) branch_parse(i int) !int {
	match i % 3 {
		0, 1 {
			field := h.word(i)!
			h.check(i)!
			if field.len > 3 {
				return field.len
			}
			return field.len
		}
		else {}
	}
	return 0
}

fn main() {
	mut h := Holder{}
	eprintln('BEGIN result_error')
	x := h.parse(0) or { 0 }
	assert x == 0
	eprintln('END result_error')
	eprintln('BEGIN result_ok')
	y := h.parse(1) or { 0 }
	assert y == 2
	eprintln('END result_ok')
	eprintln('BEGIN branch_error')
	z := h.branch_parse(0) or { 0 }
	assert z == 0
	eprintln('END branch_error')
	eprintln('BEGIN branch_ok')
	w := h.branch_parse(1) or { 0 }
	assert w == 2
	eprintln('END branch_ok')
}
"

fn test_autofree_releases_propagated_fresh_string_locals() {
	root := os.join_path(os.vtmp_dir(), 'autofree_propagation_fresh_string_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_propagation_fresh_string_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert !out.output.to_lower().contains('double free'), out.output
		// An error region also frees the error that check() returns.
		for region, expected in {
			'result_error': 2
			'result_ok':    1
			'branch_error': 2
			'branch_ok':    1
		} {
			assert out.output.contains('BEGIN ${region}\n'), out.output
			assert out.output.contains('END ${region}\n'), out.output
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

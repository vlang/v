import os

// With -autofree, a call result passed to a string parameter is freed after the call when
// the callee only reads bytes of the parameter, such as `s[i]`. A byte is a copy.
const autofree_indexed_string_param_source = "module main

fn is_high(s string) bool {
	return s.len > 0 && s[0] >= 0xCC
}

fn below(s string) bool {
	for i in 0 .. s.len {
		if s[i] >= 0xCC {
			return false
		}
	}
	return true
}

fn first_bytes(s string, n int) []u8 {
	mut out := []u8{}
	for i in 0 .. n {
		out << s[i]
	}
	return out
}

fn norm(s string) string {
	if below(s) {
		return s.clone()
	}
	return s.to_upper()
}

fn is_norm(s string) bool {
	normalized := norm(s)
	return normalized == s
}

fn cat(s1 string, s2 string) string {
	s := s1 + s2
	if is_norm(s1) && is_norm(s2) {
		return norm(s)
	}
	return s
}

fn mk(s string) string {
	return s.repeat(2)
}

fn run(l string) {
	eprintln('BEGIN index')
	for _ in 0 .. 2 {
		assert !is_high(mk(l))
		assert below(mk(l))
		bs := first_bytes(mk(l), 2)
		joined := cat(mk(l), mk('cd'))
		assert bs.len == 2 && bs[1] == `b` && joined.len == 8
	}
	eprintln('END index')
	s := cat(mk(l), mk('ef'))
	churn := ['q'.repeat(10), 'r'.repeat(10)]
	assert s == 'ababefef' && churn.len == 2
}

fn main() {
	run('ab'.repeat(1))
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_indexed_string_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_indexed_string_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_indexed_string_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['index'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

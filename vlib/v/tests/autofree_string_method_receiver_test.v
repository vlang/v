import os

// With -autofree, a string temporary that is only the receiver of a builtin string method
// is freed after the call. The method returns a scalar or a copy. A callee that calls
// such a method on a parameter also only reads it.
const autofree_string_method_receiver_source = "module main

fn between(line string) string {
	return line.all_after('(').all_before(')')
}

fn shout(s string) string {
	return s + '!'
}

fn trimmed(line string) int {
	t := line[2..].trim_space()
	return t.len
}

fn has_q(s string) bool {
	for c in s.runes() {
		if c == `q` {
			return true
		}
	}
	return false
}

fn rune_count(s string) int {
	return s.runes().len
}

fn main() {
	n := 3
	line := '  hello (world) 12'.repeat(2)
	eprintln('BEGIN slice')
	for _ in 0 .. 2 {
		assert trimmed(line) == 34
		assert line[2..].starts_with('hello')
		a := line[1..5].bytes()
		assert a.len == 4
		b := line[2..].to_upper()
		assert b.len == 34
	}
	eprintln('END slice')
	eprintln('BEGIN call')
	for _ in 0 .. 2 {
		println(between(line))
		a := shout(line).trim_space()
		assert a.len == 35
		b := line.to_lower().clone()
		assert b.len == 36
		assert line.all_after_last(' ').int() == 12
	}
	eprintln('END call')
	eprintln('BEGIN chain')
	for _ in 0 .. 2 {
		a := line.replace('hello', 'bye').trim_space().split(' ')
		assert a.len == 7 && a[0] == 'bye'
	}
	eprintln('END chain')
	eprintln('BEGIN runes')
	for _ in 0 .. 2 {
		assert !has_q('item \${n}')
		assert rune_count('item \${n}') == 6
	}
	eprintln('END runes')
	k := 3
	eprintln('BEGIN interpolated')
	for _ in 0 .. 2 {
		upper := 'x\${k}'.to_upper()
		lower := ('Q' + upper).to_lower()
		assert upper == 'X3' && lower == 'qx3'
	}
	eprintln('END interpolated')
	eprintln('BEGIN utf8')
	mut width := 0
	for _ in 0 .. 2 {
		width += line[2..].len_utf8()
		width += line.to_upper().len_utf8()
	}
	eprintln('END utf8')
	assert width == 140
	eprintln('BEGIN compare')
	mut order := 0
	for _ in 0 .. 2 {
		order += line[2..].compare('m')
		order += line.to_upper().compare('M')
	}
	eprintln('END compare')
	assert order == -4
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_string_method_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_method_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_method_receiver_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['slice', 'call', 'chain', 'runes', 'interpolated', 'utf8', 'compare'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

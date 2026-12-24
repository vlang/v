import os

// With -autofree, a function that copies a scalar element of an array parameter into a
// positional struct field, as in `LikeChar{runes[i], false}`, only reads the array, so the
// caller frees a new array that it passes, such as `s.runes()`.
const autofree_positional_field_copy_source = "module main

struct LikeChar {
	r    rune
	wild bool
}

fn like_chars(runes []rune) []LikeChar {
	mut chars := []LikeChar{cap: runes.len}
	for i in 0 .. runes.len {
		chars << LikeChar{runes[i], runes[i] == `%`}
	}
	return chars
}

fn first_char(runes []rune) LikeChar {
	return LikeChar{runes[0], false}
}

fn main() {
	mut n := 0
	eprintln('BEGIN array')
	for _ in 0 .. 3 {
		chars := like_chars('a%b'.runes())
		n += chars.len
	}
	eprintln('END array')
	eprintln('BEGIN struct')
	for _ in 0 .. 3 {
		c := first_char('a%b'.runes())
		n += int(c.r)
	}
	eprintln('END struct')
	assert n == 300
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_positional_field_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_positional_field_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_positional_field_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['array', 'struct'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

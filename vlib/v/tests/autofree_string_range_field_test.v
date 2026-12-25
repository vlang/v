import os

// With -autofree, a string range (`s[a..b]`) in a struct literal field is a new string
// from `substr`, so the struct owns it without a clone, and nothing leaks.
const autofree_string_range_field_source = "module main

struct Token {
	kind int
	text string
}

struct Lexer {
	text string
mut:
	pos int
}

fn (mut l Lexer) positional() Token {
	start := l.pos
	l.pos += 2
	return Token{1, l.text[start..l.pos]}
}

fn named(s string) Token {
	return Token{
		kind: 2
		text: s[1..3]
	}
}

fn main() {
	mut l := &Lexer{
		text: 'abcdef'.repeat(1)
	}
	mut n := 0
	eprintln('BEGIN positional')
	for _ in 0 .. 3 {
		t := l.positional()
		n += t.text.len
	}
	eprintln('END positional')
	eprintln('BEGIN named')
	for _ in 0 .. 3 {
		t := named(l.text)
		n += t.text.len
	}
	eprintln('END named')
	assert l.text == 'abcdef'
	assert n == 12
	unsafe {
		l.text.free()
		free(l)
	}
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_string_range_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_range_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_range_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['positional', 'named'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

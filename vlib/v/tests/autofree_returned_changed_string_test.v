import os

// A returned local owns its string after `s += x` or `s = s.trim_right('0')`, and after a copy of it
// went into a field, so the caller frees the result.
const autofree_changed_string_source = "struct Name {
	text string
}

struct Parser {
mut:
	names []Name
	texts []string
	last  string
}

fn (mut p Parser) stored(n int) Name {
	name := Name{'a'.repeat(n)}
	if n > 2 {
		p.names << name
	}
	return name
}

fn (mut p Parser) text(n int) string {
	mut s := 'b'.repeat(n)
	p.texts << s
	s += 'x'
	p.last = s
	return s
}

fn number(n int) string {
	mut s := '\${n}.500'
	s = s.trim_right('0')
	s += 'e0'
	return s
}

fn wrapped(n int) string {
	mut s := 'c'.repeat(n)
	s = '<' + s + '>'
	return s
}

fn literal(n int) string {
	mut s := 'd'.repeat(n)
	if n > 2 {
		s = 'none'
	}
	return s
}

fn list(n int) []string {
	mut l := []string{}
	if n > 2 {
		l = []string{cap: n}
	}
	l << 'g'.repeat(n)
	return l
}

const reserved = ['x', 'y']

fn checked(n int) string {
	name := 'j'.repeat(n)
	if name in ['x', 'y'] || name !in reserved {
		return name
	}
	if reserved.contains(name) && name > 'x' {
		return ''
	}
	return name
}

fn (mut p Parser) both(n int) []string {
	mut l := ['h'.repeat(n)]
	p.texts = l
	l = ['i'.repeat(n)]
	return l
}

// The value can be a part of another array, so the caller does not free it.
fn first(names []string) string {
	mut s := 'e'.repeat(2)
	s = names[0]
	return s
}

fn run(names []string) int {
	mut p := Parser{}
	mut n := p.stored(2).text.len + p.stored(3).text.len
	n += p.text(3).len
	n += number(3).len + wrapped(4).len + literal(1).len + literal(3).len
	n += checked(3).len + list(1).len + list(3).len + p.both(2).len
	for name in p.names {
		n += name.text.len
	}
	for text in p.texts {
		n += text.len
	}
	return n + p.last.len + names.len
}

fn main() {
	names := ['f'.repeat(3)]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(names)
	}
	eprintln('END')
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3)]
	mut p := Parser{}
	name := p.stored(3)
	text := p.text(3)
	assert more.len == 2 && first(names) == 'fff'
	assert name.text == 'aaa' && p.names[0].text == 'aaa'
	assert text == 'bbbx' && p.texts[0] == 'bbb' && p.last == 'bbbx'
	assert number(3) == '3.5e0' && wrapped(1) == '<c>'
	assert literal(3) == 'none' && literal(1) == 'd'
	assert p.both(1) == ['i'] && p.texts == ['h'] && list(3) == ['ggg']
	assert names == ['fff']
	assert total == 123
	println('ok')
}
"

fn test_autofree_frees_a_returned_string_that_the_function_changed() {
	root := os.join_path(os.vtmp_dir(), 'autofree_changed_string_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_changed_string_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}

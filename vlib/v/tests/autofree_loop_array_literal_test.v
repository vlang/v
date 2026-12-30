import os

// A `for` loop frees its array literal, so the literal has copies of values with another owner.
const autofree_loop_array_literal_source = "import os

struct Message {
	a    []string
	b    []string
	name string
}

fn new_message(n int) Message {
	return Message{['a'.repeat(n)], ['b'.repeat(n)], 'c'.repeat(n)}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn param(name string) int {
	mut total := 0
	for s in ['user', name] {
		total += s.len
	}
	return total
}

fn fields(m Message) int {
	mut total := 0
	for list in [m.a, m.b] {
		total += list[0].len
	}
	for s in [m.name, m.a[0]] {
		total += s.len
	}
	for list in [[m.name], m.b] {
		total += list[0].len
	}
	return total
}

fn fixed_param(name string) int {
	mut total := 0
	for s in [name, 'user']! {
		total += s.len
	}
	for list in [[name]!, ['user']!]! {
		total += list[0].len
	}
	return total
}

fn fixed_fields(m Message) int {
	mut total := 0
	for list in [m.a, m.b]! {
		total += list[0].len
	}
	for s in [m.name, m.a[0]]! {
		total += s.len
	}
	for list in [[m.name]!, [m.b[0]]!] {
		total += list[0].len
	}
	for list in [[m.name], m.a]! {
		total += list[0].len
	}
	return total
}

fn paren_param(name string) int {
	mut total := 0
	for s in (['user', name]) {
		total += s.len
	}
	for s in ([(name), 'user']!) {
		total += s.len
	}
	return total
}

fn paren_fields(m Message) int {
	mut total := 0
	for list in ([m.a, m.b]) {
		total += list[0].len
	}
	for list in [(m.a), m.b] {
		total += list[0].len
	}
	for list in [([m.name]), (m.b)] {
		total += list[0].len
	}
	return total
}

fn first(m &Message) string {
	for s in [m.name, m.b[0]] {
		if s.len > 0 {
			return s
		}
	}
	return ''
}

fn check(n int) {
	name := 'c'.repeat(n)
	m := new_message(n)
	assert param(name) == n + 4
	assert fields(m) == 6 * n
	assert fixed_param(name) == 2 * (n + 4)
	assert fixed_fields(m) == 8 * n
	assert paren_param(name) == 2 * (n + 4)
	assert paren_fields(m) == 6 * n
	for list in [m.a, m.b, m.a] {
		assert list[0].len == n
	}
	for list in [m.a, m.b] {
		if list.len > 0 {
			break
		}
	}
	mut kept := []string{}
	for s in [m.name, name] {
		kept << s
	}
	result := first(&m)
	reuse(n)
	assert name == 'c'.repeat(n)
	assert m.a == ['a'.repeat(n)]
	assert m.b == ['b'.repeat(n)]
	assert m.name == name
	assert kept == [name, name]
	assert result == name
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_loop_array_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_loop_array_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_loop_array_literal_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

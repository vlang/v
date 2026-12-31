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

// A string range is a new string, so the literal takes it without a copy. A range of an array
// shares the elements of the array, so the literal still copies it.
const autofree_loop_range_literal_source = "import os

struct Message {
	a    []string
	name string
}

fn string_ranges(s string, m Message) int {
	mut total := 0
	for x in [s[1..3], s[2..4]] {
		total += x.len
	}
	for x in [s[1..], s[..4], s#[-2..]] {
		total += x.len
	}
	for x in [s, s[2..4], m.a[0], m.a[0][1..3], m.name[..2]] {
		total += x.len
	}
	for x in ([(s[1..3]), m.name]) {
		total += x.len
	}
	for x in [s[1..3], s[2..4]] {
		if x.len > 0 {
			break
		}
	}
	return total
}

fn nested_ranges(s string, m Message) int {
	mut total := 0
	for x in [s[1..3], m.name[2..4]]! {
		total += x.len
	}
	for list in [[s[1..3]], [m.name[1..2], s]] {
		total += list[0].len
	}
	for list in [[s[1..3]]!, [m.name[1..2]]!] {
		total += list[0].len
	}
	return total
}

fn kept_ranges(s string) int {
	mut kept := []string{}
	for x in [s[1..3], s[2..4]] {
		kept << x
	}
	assert kept[0] == 'bc' && kept[1] == 'cd'
	return kept.len
}

fn array_ranges(list []string, m Message) int {
	mut total := 0
	for part in [list[..1], list[1..]] {
		total += part[0].len
	}
	for part in [m.a[..1], m.a] {
		total += part[0].len
	}
	return total
}

fn main() {
	n := os.args.len + 5
	s := 'abcdef'.repeat(n)
	list := ['x'.repeat(n), 'y'.repeat(n)]
	m := Message{['z'.repeat(n)], 'c'.repeat(n)}
	for _ in 0 .. 3 {
		eprintln('BEGIN string')
		total := string_ranges(s, m)
		eprintln('END string')
		assert total == 2 * s.len + 2 * n + 17
		eprintln('BEGIN nested')
		nested := nested_ranges(s, m)
		eprintln('END nested')
		assert nested == 10
		eprintln('BEGIN kept')
		kept := kept_ranges(s)
		eprintln('END kept')
		assert kept == 2
		eprintln('BEGIN array')
		parts := array_ranges(list, m)
		eprintln('END array')
		assert parts == 4 * n
	}
	assert s == 'abcdef'.repeat(n)
	assert list == ['x'.repeat(n), 'y'.repeat(n)]
	assert m.a == ['z'.repeat(n)]
	assert m.name == 'c'.repeat(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_loop_range_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_loop_range_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_loop_range_literal_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['string', 'nested', 'kept', 'array'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${r}'
		}
	}
}

import os

// An array that `if x := m[key]` reads belongs to its map or array, so a stored `x` is a copy.
const autofree_guard_array_store_source = "import os

struct Point {
	name string
}

struct Store {
mut:
	bytes  map[int][]u8
	names  map[int][]string
	points map[int][]Point
	nested map[int]map[int][]u8
	list   [][]string
	field  []u8
	last   []string
}

fn new_bytes(n int) []u8 {
	return []u8{len: n, init: u8(1)}
}

fn new_names(n int) []string {
	return ['a'.repeat(n), 'b'.repeat(n)]
}

fn new_store(n int) Store {
	return Store{
		bytes:  {
			1: new_bytes(n)
		}
		names:  {
			1: new_names(n)
		}
		points: {
			1: [Point{'p'.repeat(n)}]
		}
		nested: {
			1: {
				1: new_bytes(n)
			}
		}
		list:   [new_names(n), new_names(n)]
	}
}

fn store_values(mut s Store) {
	if x := s.bytes[1] {
		s.bytes[2] = x
		s.bytes[3] = x
		s.field = x
	}
	if x := s.names[1] {
		s.names[2] = x
		s.last = x
		s.list[0] = x
	}
	if x := s.points[1] {
		s.points[2] = x
	}
	if x := s.nested[1][1] {
		s.nested[2][1] = x
	}
	if x := s.list[1] {
		s.names[3] = x
	}
	if x := s.bytes[1] {
		s.bytes[1] = x
	}
}

fn store_local(n int) int {
	mut m := {
		1: new_names(n)
	}
	if x := m[1] {
		m[2] = x
	}
	m.delete(1)
	return m[2][1].len
}

fn check(n int) {
	mut s := new_store(n)
	for _ in 0 .. 3 {
		s.names[1] = new_names(n)
		s.points[1] = [Point{'p'.repeat(n)}]
		s.bytes[1] = new_bytes(n)
		s.nested[1] = {
			1: new_bytes(n)
		}
		store_values(mut s)
		if mut x := s.bytes[1] {
			x << 2
			s.bytes[4] = x
		}
		s.bytes.delete(1)
		s.names.delete(1)
		s.points.delete(1)
		s.nested.delete(1)
		s.list[1] = new_names(n)
		// These reuse storage that was freed by mistake.
		other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		filler := []u8{len: n, init: u8(9)}
		assert other.len == 3 && filler.len == n
		assert s.bytes[2] == new_bytes(n)
		assert s.bytes[3] == new_bytes(n)
		assert s.bytes[4].len == n + 1 && s.bytes[4].last() == 2
		assert s.field == new_bytes(n)
		assert s.names[2] == new_names(n)
		assert s.names[3] == new_names(n)
		assert s.last == new_names(n)
		assert s.list[0] == new_names(n)
		assert s.points[2][0].name == 'p'.repeat(n)
		assert s.nested[2][1] == new_bytes(n)
		assert store_local(n) == n
	}
}

fn run(n int) int {
	mut s := new_store(n)
	store_values(mut s)
	return s.field.len + s.names[3].len + store_local(n)
}

fn main() {
	n := os.args.len + 3
	run(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += run(n)
	}
	eprintln('END')
	assert sum == 3 * run(n)
	check(n)
	println('ok')
}
"

fn test_autofree_guard_array_store() {
	root := os.join_path(os.vtmp_dir(), 'autofree_guard_array_store_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_guard_array_store_source) or { panic(err) }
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

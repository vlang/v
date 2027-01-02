import os

// With -autofree, an array literal copies a field of a parameter, so the caller owns the whole
// returned array and must free it.
const autofree_returned_literal_field_source = "struct Data {
	root []u8
}

struct Item {
	node []u8
	name string
}

struct Node {
	blob []u8
	name string
	data &Data = unsafe { nil }
	subs []string
}

fn from_value(n Node) []Item {
	return [Item{ node: n.blob, name: n.name }]
}

fn from_reference(n &Node) []Item {
	return [Item{ node: n.blob, name: n.name }]
}

fn from_pointer(n Node) ![]Item {
	if n.name.len == 0 {
		return error('no name')
	}
	return [Item{ node: n.data.root }]
}

fn from_slice(n Node) []Item {
	return [Item{ node: n.blob[1..3] }, Item{ node: n.blob[2..] }]
}

fn strings(n Node) []string {
	return [n.name, n.subs[0]]
}

interface Source {
	names() []string
}

struct Stored {
	list []string
}

fn (s Stored) names() []string {
	return s.list
}

struct Single {
	name string
}

fn (s Single) names() []string {
	return [s.name]
}

fn count(s Source) int {
	names := s.names()
	return names.len
}

// The literal makes no copy here, so the caller does not own the string.
@[manualfree]
fn manual(n Node) []string {
	return [n.name]
}

fn main() {
	data := &Data{[]u8{len: 6, init: 9}}
	n := Node{[]u8{len: 5, init: 7}, 'name '.repeat(2), data, ['sub '.repeat(2)]}
	stored := Source(Stored{['one '.repeat(2)]})
	single := Source(Single{'two '.repeat(2)})
	mut t := 0
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		a := from_value(n)
		b := from_reference(&n)
		c := from_slice(n)
		d := strings(n)
		t += a.len + b.len + c.len + d.len + count(stored) + count(single)
		for item in from_pointer(n)! {
			t += item.node.len
		}
	}
	eprintln('END')
	assert t == 42
	for _ in 0 .. 3 {
		m := manual(n)
		assert m == ['name name ']
	}
	more := [][]u8{len: 4, init: []u8{len: 5, init: 1}}
	assert more.len == 4
	assert n.blob == [u8(7), 7, 7, 7, 7]
	assert n.name == 'name name '
	assert data.root == [u8(9), 9, 9, 9, 9, 9]
	assert n.subs == ['sub sub ']
	assert stored.names() == ['one one ']
	assert single.names() == ['two two ']
	println('ok')
}
"

fn test_autofree_frees_a_returned_array_literal_with_a_field_of_a_parameter() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_literal_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_literal_field_source) or { panic(err) }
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

import os

// A struct literal that is the argument for a sum type parameter owns the copies of the fields
// in it. The caller frees them, also when another variant of the sum type holds a pointer.
const autofree_literal_sum_arg_source = "struct Slot {
	name string
}

struct Shared {
	slot &Slot
}

struct Data {
	name string
	list []string
}

type Any = Data | Shared | string

struct Node {
	name string
	slot ?&Slot
	list []string
}

struct Expr {
	op   string
	data Any
}

struct Keep {
mut:
	last  Any = 'none'
	all   []Any
	names []string
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn new_expr(op string, data Any) Expr {
	return Expr{
		op:   op
		data: data
	}
}

fn (node Node) compile(op string) Expr {
	return new_expr(op, Data{
		name: node.name
		list: node.list
	})
}

fn (mut k Keep) keep(data Any) {
	k.last = data
	k.all << data
	if data is Data {
		k.names << data.name
	}
}

fn same(data Any) Any {
	return data
}

fn name(data Any) string {
	return if data is Data { data.name } else { '?' }
}

fn run() int {
	node := Node{
		name: text(`n`, 3)
		list: [text(`l`, 2)]
	}
	a := node.compile('a')
	b := new_expr('b', Data{ name: node.name })
	mut k := Keep{}
	k.keep(Data{ name: node.name, list: node.list })
	n := name(a.data).len + name(b.data).len + name(k.last).len + name(k.all[0]).len
	return n + k.names[0].len
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 45
	node := Node{
		name: text(`n`, 3)
		list: [text(`l`, 2)]
	}
	kept := same(Data{ name: node.name, list: node.list })
	mut k := Keep{}
	k.keep(Data{ name: node.name, list: node.list })
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 2), text(`x`, 3), text(`w`, 2)]
	assert more == ['zzz', 'yy', 'xxx', 'ww']
	assert name(kept) == 'nnn' && name(k.last) == 'nnn' && name(k.all[0]) == 'nnn'
	assert k.names == ['nnn'] && node.name == 'nnn' && node.list == ['ll']
	println('ok')
}
"

fn test_autofree_frees_a_struct_literal_that_is_a_sum_type_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_sum_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_literal_sum_arg_source) or { panic(err) }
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

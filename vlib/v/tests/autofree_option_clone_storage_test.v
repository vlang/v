import os

// The copy of an array clones an option field and an IError field of each element, also with a
// handwritten clone(). The original array can then be freed.
const autofree_option_clone_storage_source = "@[heap]
struct Slot {
mut:
	refs int
}

struct Value {
	text string
	slot &Slot
}

fn (v Value) clone() Value {
	mut slot := unsafe { v.slot }
	slot.refs++
	return Value{v.text.clone(), slot}
}

fn (mut v Value) free() {
	unsafe {
		mut slot := v.slot
		slot.refs--
		v.text.free()
	}
}

type Data = Value | int

struct Node {
	args []Node
	data Data
	opt  ?Value
}

fn keep(args []Node) Node {
	return Node{
		args: args
		data: 1
	}
}

fn deeper(args []Node, big bool) !Node {
	if big {
		return error('big')
	}
	return keep(args)
}

fn run(n Node) int {
	k := keep([n])
	l := keep([n, n])
	m := deeper([n], false) or { return 0 }
	return k.args.len + l.args.len + m.args.len
}

// The clone() of Lent keeps a pointer to the value that it copies, which is in the literal.
struct Lent {
	text string
	from &Lent = unsafe { nil }
}

fn (l &Lent) clone() Lent {
	return Lent{l.text.clone(), unsafe { l }}
}

struct LentNode {
	args []LentNode
	lent ?Lent
}

fn keep_lent(args []LentNode) LentNode {
	return LentNode{
		args: args
	}
}

struct MyErr {
	Error
	text string
}

fn (e MyErr) msg() string {
	return e.text
}

struct Failure {
	err IError
}

struct ErrNode {
	args    []ErrNode
	failure ?Failure
}

fn keep_err(args []ErrNode) ErrNode {
	return ErrNode{
		args: args
	}
}

struct Name {
	text string
}

fn (n Name) clone() Name {
	return Name{n.text.clone()}
}

struct Item {
	id   string
	name ?Name
}

fn items(i Item) []Item {
	mut l := []Item{}
	l << i
	return l
}

fn option_total(e ErrNode, i Item) int {
	return keep_err([e]).args.len + keep_err([e, e]).args.len + items(i).len
}

fn main() {
	mut slot := &Slot{1}
	n := Node{
		data: Value{'a'.repeat(3), slot}
	}
	e := ErrNode{
		failure: Failure{MyErr{
			text: 'b'.repeat(3)
		}}
	}
	i := Item{'c'.repeat(3), Name{'d'.repeat(3)}}
	eprintln('BEGIN')
	mut t := 0
	for _ in 0 .. 3 {
		t += run(n) + option_total(e, i)
	}
	eprintln('END')
	lent := LentNode{
		lent: Lent{
			text: 'e'.repeat(3)
		}
	}
	kept := keep_lent([lent])
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(64), 'w'.repeat(96)]
	assert more.len == 4
	assert t == 24
	assert slot.refs == 1
	d := n.data
	if d is Value {
		assert d.text == 'aaa'
	}
	f := e.failure or { panic('no error') }
	assert f.err.msg() == 'bbb'
	name := i.name or { panic('no name') }
	assert name.text == 'ddd'
	copied := kept.args[0].lent or { panic('no value') }
	assert copied.text == 'eee'
	println('ok')
}
"

fn test_autofree_frees_an_array_whose_elements_have_an_option_with_a_clone() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_clone_storage_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_clone_storage_source) or { panic(err) }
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

import os

const reassign_after_move_types = "module main

struct Res implements Drop {
	name string
}

fn (mut r Res) drop() {
	println('drop \${r.name}')
}

fn make(i int) ?Res {
	if i == 1 {
		return none
	}
	return Res{
		name: 'r\${i}'
	}
}

fn eat(r Res) int {
	return r.name.len
}
"

fn run_reassign_after_move(name string, body string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'ownership_reassign_after_move_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, '${name}.v')
	os.write_file(source, reassign_after_move_types + body) or { panic(err) }
	return os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-ownership', '-gc', 'none', 'run',
		source])
}

// A moved local that gets a new value from an `or` block owns it: it can be moved again, and
// each value is dropped once.
fn test_local_moved_before_or_value_is_owned_again() {
	out := run_reassign_after_move('before', "
fn use(i int) int {
	mut s := Res{
		name: 'a'
	}
	n := eat(s)
	s = make(i) or { Res{
		name: 'z'
	} }
	m := eat(s)
	s = make(i + 1) or { Res{
		name: 'y'
	} }
	return n + m + s.name.len
}

fn main() {
	println(use(0))
	println(use(1))
}
")
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().split_into_lines() == ['drop a', 'drop r0', 'drop y', '4', 'drop a',
		'drop z', 'drop r2', '4'], out.output
}

// If only a field was moved, the assignment drops the whole old value with it, so the later use
// of the field stays rejected.
fn test_field_moved_before_or_value_is_rejected() {
	out := run_reassign_after_move('field', "
struct Plain {
mut:
	name string
}

fn plain(i int) ?Plain {
	return if i == 1 { none } else { Plain{ name: 'p\${i}' } }
}

fn length(s string) int {
	return s.len
}

fn use(i int) int {
	mut p := Plain{
		name: 'first'.clone()
	}
	n := length(p.name)
	p = plain(i) or { Plain{
		name: 'none'.clone()
	} }
	return n + p.name.len
}

fn main() {
	println(use(0))
}
")
	assert out.exit_code != 0
	assert out.output.contains('use of moved value: `p.name`'), out.output
}

// The assignment drops the old value on every path, so a move inside one of the branches
// still rejects later uses of the local.
fn test_local_moved_inside_assigned_branch_is_rejected() {
	out := run_reassign_after_move('inside', "
fn use(i int) int {
	mut s := Res{
		name: 'a'
	}
	s = if i > 1 {
		eat(s)
		Res{
			name: 'b'
		}
	} else {
		Res{
			name: 'c'
		}
	}
	return s.name.len
}

fn main() {
	println(use(2))
}
")
	assert out.exit_code != 0, out.output
	assert out.output.contains('use of moved value: `s`'), out.output
}

// A field read into another value keeps its storage when the whole struct is replaced, whether
// its function is declared before or after the function that returns the struct, and whatever
// takes the field: a local, a container, a literal, a `mut` argument, or a call that returns it.
fn test_stored_field_survives_replaced_struct() {
	types := '
struct Inner {
mut:
	a []string
}

struct Item {
mut:
	tag   []string
	name  string
	inner Inner
}

struct Holder {
mut:
	item Item
}
'
	helpers := "
fn item(i int) Item {
	return Item{['tag\${i}'], 'name\${i}', Inner{['inner\${i}']}}
}

fn same(a []string) []string {
	return a
}

fn keep(mut list []string, s string) {
	list << s
}

fn (mut i Inner) set(a []string) {
	i.a = a
}
"
	main_fn := "
fn main() {
	for i in 0 .. 3 {
		mut p := item(i)
		tag := p.tag
		p = item(10)
		inner := p.inner.a
		p = item(11)
		returned := same(p.tag)
		p = item(12)
		mut names := []string{}
		names << p.name
		p = item(13)
		keep(mut names, p.name)
		p = item(14)
		literal := Inner{p.tag}
		p = item(15)
		mut stored := Inner{}
		stored.set(p.tag)
		p = item(16)
		mut lists := [][]string{}
		for k in 20 .. 22 {
			p = item(k)
			lists << p.tag
		}
		mut h := Holder{item(17)}
		held := h.item.tag
		h.item = item(18)
		mut picked := []string{}
		if i >= 0 {
			picked = h.item.tag
		}
		h = Holder{item(19)}
		println('\${tag} \${inner} \${returned} \${names} \${literal.a} \${stored.a}')
		println('\${lists} \${held} \${picked} \${p.tag} \${h.item.tag}')
	}
}
"
	line := "['tag#'] ['inner10'] ['tag11'] ['name12', 'name13'] ['tag14'] ['tag15']\n" +
		"[['tag20'], ['tag21']] ['tag17'] ['tag18'] ['tag21'] ['tag19']\n"
	mut expected := ''
	for i in 0 .. 3 {
		expected += line.replace('#', i.str())
	}
	for name, body in {
		'callers_first': types + main_fn + helpers
		'callers_last':  types + helpers + main_fn
	} {
		out := run_reassign_after_move(name, body)
		assert out.exit_code == 0, '${name}: ${out.output}'
		assert out.output.ends_with(expected), '${name}: ${out.output}'
	}
}

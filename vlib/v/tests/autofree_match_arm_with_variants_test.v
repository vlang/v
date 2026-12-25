import os

// With -autofree, a match arm for several variants is generated once for each variant.
// Every copy must keep the copies of values that the checker asked for, or a local that
// the arm returns in an array, a struct or a map is freed twice.
const autofree_match_arm_with_variants_source = "module main

struct Item {
	name string
	args []string
}

struct Box {
	item Item
	n    int
}

struct A {
	s string
	l []string
}

struct B {
	s string
	l []string
}

struct C {
	s string
}

type Node = A | B | C

fn (a A) make() !Item { return Item{a.s.repeat(2), ['a'.repeat(2)]} }

fn (b B) make() !Item { return Item{b.s.repeat(2), ['b'.repeat(2)]} }

fn cond(n int) bool { return n > 5 }

struct Keep {
mut:
	items []Item
	last  string
}

fn in_array(n Node) ![]Item {
	match n {
		C { return error('no') }
		A, B {
			e := n.make()!
			return [e]
		}
	}
}

fn in_struct(n Node) !Box {
	match n {
		C { return error('no') }
		A, B {
			e := n.make()!
			return Box{e, 1}
		}
	}
}

fn as_is(n Node) !Item {
	match n {
		C { return error('no') }
		A, B {
			e := n.make()!
			return e
		}
	}
}

fn field(n Node) !string {
	match n {
		C { return error('no') }
		A, B {
			return n.s
		}
	}
}

fn element(n Node) !string {
	match n {
		C { return error('no') }
		A, B {
			return n.l[0]
		}
	}
}

fn two_locals(n Node) ![]Item {
	match n {
		C { return error('no') }
		A, B {
			e := n.make()!
			if cond(e.name.len) { return []Item{} }
			f := n.make()!
			return [e, f]
		}
	}
}

fn pushed(n Node) ![]Item {
	match n {
		C { return error('no') }
		A, B {
			e := n.make()!
			mut o := []Item{}
			o << e
			return o
		}
	}
}

fn kept(n Node, mut k Keep) !int {
	match n {
		C { return error('no') }
		A, B {
			e := n.make()!
			k.items << e
			k.last = n.s
			return k.items.len
		}
	}
}

fn looped(n Node) ![]string {
	match n {
		C { return error('no') }
		A, B {
			mut o := []string{}
			for x in n.l { o << x }
			return o
		}
	}
}

fn in_map(n Node) !map[string]Item {
	match n {
		C { return error('no') }
		A, B {
			e := n.make()!
			return {
				'k': e
			}
		}
	}
}

fn main() {
	z := 3
	eprintln('BEGIN lit')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := in_array(n)!
		assert v[0].name.len == 4 && v[0].args[0].len == 2
	}
	eprintln('END lit')
	eprintln('BEGIN box')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := in_struct(n)!
		assert v.item.name.len == 4
	}
	eprintln('END box')
	eprintln('BEGIN plain')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := as_is(n)!
		assert v.name.len == 4
	}
	eprintln('END plain')
	eprintln('BEGIN fld')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := field(n)!
		assert v.len == 2
	}
	eprintln('END fld')
	eprintln('BEGIN elem')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := element(n)!
		assert v.len == 2
	}
	eprintln('END elem')
	eprintln('BEGIN two')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := two_locals(n)!
		assert v.len == 2 && v[1].name.len == 4
	}
	eprintln('END two')
	eprintln('BEGIN push')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := pushed(n)!
		assert v[0].name.len == 4
	}
	eprintln('END push')
	eprintln('BEGIN keep')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		mut k := Keep{}
		v := kept(n, mut k)!
		assert v > 0 && k.last.len == 2 && k.items[0].name.len == 4
	}
	eprintln('END keep')
	eprintln('BEGIN loop')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := looped(n)!
		assert v[0].len == 2
	}
	eprintln('END loop')
	eprintln('BEGIN mapm')
	for i in 0 .. 4 {
		n := if i % 2 == 0 { Node(A{'x\${z}', ['p\${z}']}) } else { Node(B{'y\${z}', ['q\${z}']}) }
		v := in_map(n)!
		assert v['k'].name.len == 4
	}
	eprintln('END mapm')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_match_arm_with_variants() {
	root := os.join_path(os.vtmp_dir(), 'autofree_match_arm_with_variants_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_match_arm_with_variants_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['lit', 'box', 'fld', 'two', 'push', 'keep', 'loop', 'mapm'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A copied arm must also keep the index reads that move a value out of its container. Without
// the move, `m['k'] = a` frees the storage that `a` still uses.
const ownership_match_arm_index_move_source = "module main

struct A {
	n int
}

struct B {
	n int
}

struct C {}

type Node = A | B | C

fn run(n Node) string {
	match n {
		C { return '' }
		A, B {
			mut m := map[string][]int{}
			mut a := m['k'] or { []int{} }
			a << n.n
			m['k'] = a
			mut b := m['k'] or { []int{} }
			b << n.n + 1
			m['k'] = b
			return m.str()
		}
	}
}

fn main() {
	println(run(Node(A{1})))
	println(run(Node(B{5})))
}
"

fn test_ownership_match_arm_with_variants_keeps_index_moves() {
	root := os.join_path(os.vtmp_dir(), 'ownership_match_arm_index_move_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, ownership_match_arm_index_move_source) or { panic(err) }
	c_file := os.join_path(root, 'main.c')
	built := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-ownership',
		'-gc', 'none', '-o', c_file, source])
	assert built.exit_code == 0, built.output
	generated := os.read_file(c_file) or { panic(err) }
	body := generated.all_after_last('string run(').all_before('\n}\n')
	// A moving read clears the map slot: two reads in each of the two copied arms.
	cleared := body.split_into_lines().filter(it.trim_space().starts_with('*(Array*)(')
		&& it.contains('= __new_array_noscan(')).len
	assert cleared == 4, body
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-ownership',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.contains("{'k': [1, 2]}\n{'k': [5, 6]}"), out.output
}

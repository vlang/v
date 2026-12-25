import os

// With -autofree, `if e is Leaf { return e }` of a by-value sum parameter `e`
// returned a copy of the variant, but the function was also recorded as
// returning its parameter. So the caller copied the result again and leaked the
// first copy. The copy can share storage through a pointer variant (`pointer`).
const autofree_returned_param_variant_source = "struct Leaf {
	s string
}

struct Num {
	s string
}

type Inner = Leaf | Num

struct Other {
	s string
}

type Outer = Inner | Other

struct Cell {
	s string
}

type Ref = &Cell | Leaf

type Wrap = Other | Ref

fn ref_of(e Wrap) ?Ref {
	if e is Ref {
		return e
	}
	return none
}

fn use_ref(e Wrap) int {
	r := ref_of(e) or { return 0 }
	return r.type_name().len
}

fn inner_of(e Outer) ?Inner {
	if e is Inner {
		return e
	}
	return none
}

fn leaf_of(e Inner) ?Leaf {
	if e is Leaf {
		return e
	}
	return none
}

fn use_inner(e Outer) int {
	inner := inner_of(e) or { return 0 }
	return inner.type_name().len
}

fn use_leaf(e Inner) int {
	leaf := leaf_of(e) or { return 0 }
	return leaf.s.len
}

fn main() {
	mut t := 0
	eprintln('BEGIN inner')
	for i in 0 .. 3 {
		e := Outer(Inner(Leaf{'a'.repeat(i + 1)}))
		t += use_inner(e)
	}
	eprintln('END inner')
	eprintln('BEGIN leaf')
	for i in 0 .. 3 {
		e := Inner(Leaf{'a'.repeat(i + 1)})
		t += use_leaf(e)
	}
	eprintln('END leaf')
	eprintln('BEGIN pointer')
	for i in 0 .. 3 {
		e := Wrap(Ref(Leaf{'a'.repeat(i + 1)}))
		t += use_ref(e)
	}
	eprintln('END pointer')
	println(t)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_param_variant() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_param_variant_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_param_variant_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['inner', 'leaf', 'pointer'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

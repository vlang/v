import os

// These functions return their parameter or fail. If they fail, no result contains the argument, so
// the caller must free it.
const autofree_generic_argument_copy_source = "struct Name {
	text string
}

fn (n Name) bound(extra int) !Bound {
	if extra > 9 {
		return error('too big')
	}
	return Bound{n.text, extra}
}

fn (n Name) same() Name {
	return n
}

struct Num {
	n int
}

fn (n Num) bound(extra int) !Bound {
	return Bound{'num', n.n + extra}
}

type Value = Name | Num

fn (v Value) bound(extra int) !Bound {
	return match v {
		Name { v.bound(extra)! }
		Num { v.bound(extra)! }
	}
}

struct Bound {
	text string
	n    int
}

fn size[T](value T) int {
	return match value {
		Name { value.text.len }
		Num { value.n }
	}
}

fn checked[T](value T) !int {
	return match value {
		Name { value.text.len }
		Num { value.n }
	}
}

fn compiled[T](value T, extra int) !Bound {
	mut result := value.bound(extra)!
	return result
}

fn copied[T](value T) T {
	return value.same()
}

fn by_reference(value &Value) int {
	return size(value) + size(*value)
}

fn run(i int) int {
	name := Value(Name{'n'.repeat(i)})
	num := Value(Num{i})
	one := Name{'x'.repeat(i)}
	mut total := size(name) + size(num) + by_reference(&name)
	total += checked(name) or { 0 }
	a := compiled(name, i) or { return 0 }
	b := compiled(num, i) or { return 0 }
	c := compiled(one, i) or { return 0 }
	d := copied(one)
	total += a.text.len + a.n + b.text.len + b.n + c.text.len + c.n + d.text.len
	// The arguments are still valid.
	return total + size(name) + one.text.len
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		for i in 1 .. 6 {
			total += run(i)
		}
	}
	eprintln('END')
	assert total == 675
	println('ok')
}
"

fn test_autofree_does_not_copy_an_argument_that_a_generic_function_only_reads() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_argument_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_argument_copy_source) or { panic(err) }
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

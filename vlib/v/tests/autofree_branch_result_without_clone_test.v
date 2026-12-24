import os

// With -autofree, a local that is the value of an `if` or `match` branch gives its storage to
// the result when its type cannot be cloned, such as a sum type with a pointer variant. The
// branch must not free it too.
const autofree_branch_result_without_clone_source = "import os

struct Call {
	name string
}

type Element = &Call | string

struct Handle {
	name string
mut:
	open bool
}

fn (mut h Handle) free() {
	unsafe { h.name.free() }
}

fn by_if(n int) []Element {
	return if n == 0 {
		[]Element{}
	} else {
		mut out := []Element{}
		out << 'a'.repeat(n)
		out
	}
}

fn by_match(n int) []Element {
	return match n {
		0 {
			[]Element{}
		}
		else {
			mut out := []Element{}
			other := 'o'.repeat(n)
			out << other
			out << 'b'.repeat(n)
			out
		}
	}
}

fn by_assign(n int) []Element {
	result := if n > 100 {
		[]Element{}
	} else {
		mut out := []Element{}
		out << 'c'.repeat(n)
		out
	}
	return result
}

fn nested(n int) []Element {
	return if n == 0 {
		[]Element{}
	} else if n == 1 {
		mut one := []Element{}
		one << 'd'.repeat(n)
		one
	} else {
		mut many := []Element{}
		many << 'e'.repeat(n)
		many << 'f'.repeat(n)
		many
	}
}

fn handle(n int) Handle {
	return if n == 0 {
		Handle{}
	} else {
		h := Handle{
			name: 'h'.repeat(n)
		}
		h
	}
}

fn size(elements []Element) int {
	mut n := 0
	for element in elements {
		if element is string {
			n += element.len
		}
	}
	return n
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len + 1
	mut total := 0
	eprintln('BEGIN results')
	for _ in 0 .. 3 {
		a := by_if(n)
		total += size(a)
		b := by_match(n)
		total += size(b)
		c := by_assign(n)
		total += size(c)
		d := nested(n)
		total += size(d)
		h := handle(n)
		total += h.name.len
	}
	eprintln('END results')
	assert total == 42
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_branch_result_without_clone() {
	root := os.join_path(os.vtmp_dir(), 'autofree_branch_result_without_clone_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_branch_result_without_clone_source) or { panic(err) }
	// A caller that is checked in parallel with its callee may not know that it owns the
	// result, so only the serial build has to free everything.
	for mode in ['-no-parallel', ''] {
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc']
		if mode != '' {
			args << mode
		}
		args << ['run', source]
		out := os.exec(args)
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.contains('ok'), out.output
		r := region(out.output, 'results')
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		assert allocs > 0, out.output
		frees := r.count('free ptr:')
		if mode == '-no-parallel' {
			assert frees == allocs, '${mode}: ${out.output}'
		} else {
			assert frees <= allocs, '${mode}: ${out.output}'
		}
	}
}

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

// Another branch can yield a value that belongs to the caller or to a global. The result then
// frees neither of them.
const autofree_mixed_branch_result_source = "import os

struct Call {
	name string
}

type Element = &Call | string

__global shared_elements []Element
__global shared_handle Handle

struct Handle {
	name string
}

fn (mut h Handle) free() {
	unsafe { h.name.free() }
}

fn handle_param(p Handle, own bool) int {
	r := if own {
		h := Handle{name: 'h'.repeat(5)}
		h
	} else {
		p
	}
	return r.name.len
}

fn handle_global(own bool) int {
	r := if own {
		h := Handle{name: 'g'.repeat(5)}
		h
	} else {
		shared_handle
	}
	return r.name.len
}

fn elements(n int) []Element {
	mut out := []Element{}
	out << 'e'.repeat(n)
	return out
}

fn if_param(p []Element, own bool) int {
	r := if own {
		mut out := []Element{}
		out << 'e'.repeat(5)
		out
	} else {
		p
	}
	return size(r)
}

fn match_param(p []Element, kind int) int {
	r := match kind {
		0 {
			out := elements(5)
			out
		}
		else {
			p
		}
	}
	return size(r)
}

fn if_global(own bool) int {
	r := if own {
		out := elements(5)
		out
	} else {
		shared_elements
	}
	return size(r)
}

fn match_global(kind int) int {
	r := match kind {
		0 {
			out := elements(5)
			out
		}
		else {
			shared_elements
		}
	}
	return size(r)
}

fn nested_param(p []Element, kind int) int {
	r := if kind == 0 {
		out := elements(5)
		out
	} else if kind == 1 {
		elements(6)
	} else {
		match kind {
			2 {
				inner := elements(7)
				inner
			}
			else {
				p
			}
		}
	}
	return size(r)
}

fn returned_param(p []Element, own bool) []Element {
	return if own {
		out := elements(5)
		out
	} else {
		p
	}
}

fn size(items []Element) int {
	mut n := 0
	for item in items {
		if item is string {
			n += item.len
		}
	}
	return n
}

fn main() {
	n := os.args.len + 3
	p := elements(n)
	shared_elements = elements(n)
	handle := Handle{name: 'p'.repeat(n)}
	shared_handle = Handle{name: 's'.repeat(n)}
	mut total := 0
	eprintln('BEGIN borrowed')
	for _ in 0 .. 3 {
		assert handle_param(handle, false) == n
		assert handle_global(false) == n
		total += if_param(p, false)
		total += match_param(p, 1)
		total += if_global(false)
		total += match_global(1)
		total += nested_param(p, 3)
		r := returned_param(p, false)
		total += size(r)
	}
	eprintln('END borrowed')
	assert total == 18 * n
	assert handle_param(handle, true) == 5
	assert handle_global(true) == 5
	assert handle.name == 'p'.repeat(n)
	assert shared_handle.name == 's'.repeat(n)
	assert if_param(p, true) == 5
	assert match_param(p, 0) == 5
	assert if_global(true) == 5
	assert match_global(0) == 5
	assert nested_param(p, 0) == 5
	assert nested_param(p, 1) == 6
	assert nested_param(p, 2) == 7
	r := returned_param(p, true)
	assert size(r) == 5
	assert size(p) == n
	assert size(shared_elements) == n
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

fn test_autofree_branch_result_that_can_be_borrowed() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_branch_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_branch_result_source) or { panic(err) }
	for mode in ['-no-parallel', ''] {
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-enable-globals', '-d', 'trace_free', '-d', 'trace_malloc', '-d',
			'trace_vcalloc']
		if mode != '' {
			args << mode
		}
		args << ['run', source]
		out := os.exec(args)
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.contains('ok'), out.output
		r := region(out.output, 'borrowed')
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
		frees := r.count('free ptr:')
		assert frees <= allocs, '${mode}: a borrowed result was freed: ${out.output}'
	}
}

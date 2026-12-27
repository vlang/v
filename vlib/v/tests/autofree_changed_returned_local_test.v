import os

// A function can change a local before it returns it, such as `c.names << x`, `c.text = x` or
// `list.sort()`. The caller must still free the result if it only uses it in an expression.
const autofree_changed_returned_local_source = "struct Weight {
	name string
	n    int
}

struct Inner {
mut:
	names []string
}

struct Costs {
mut:
	text    string
	n       int
	names   []string
	weights []Weight
	inner   Inner
}

struct Pair {
mut:
	a Costs
	b Costs
}

fn pushed(names []string) Costs {
	mut c := Costs{}
	for i in 0 .. names.len {
		c.weights << Weight{
			name: names[i].clone()
			n:    c.weights.len
		}
		c.names << names[i]
		c.inner.names << names[i].to_upper()
		c.n += names[i].len
	}
	if c.weights.len > 1 {
		c.weights[0] = Weight{'z'.repeat(2), 7}
	}
	return c
}

fn assigned(names []string) !Costs {
	if names.len == 0 {
		return error('none')
	}
	mut c := Costs{
		text: names[0].clone()
	}
	c.text = names[1].to_upper()
	c.names = [names[0].clone(), names[1].clone()]
	c.inner.names = ['q'.repeat(3)]
	c.n = names.len
	return c
}

fn borrowed(names []string, w []Weight) Costs {
	mut c := Costs{}
	c.names = names
	c.text = names[1]
	c.weights = w
	c.weights << w[0]
	return c
}

fn shared(names []string, mut p Pair) Costs {
	mut c := Costs{}
	c.names << names[0].repeat(2)
	p.a = c
	p.b.names = c.names
	return c
}

fn sorted(names []string) []string {
	mut l := []string{}
	for i in 0 .. names.len {
		l << names[i].repeat(2)
	}
	l.sort(a > b)
	l.reverse_in_place()
	l.sort()
	return l
}

fn weights(names []string) []Weight {
	mut l := []Weight{}
	for i in 0 .. names.len {
		l << Weight{names[i].clone(), i}
	}
	l.sort(a.n > b.n)
	return l
}

fn total_of(c Costs) int {
	return c.names.len + c.weights.len + c.text.len
}

fn pushed_total(names []string) int {
	x := pushed(names)
	return pushed(names).weights.len + total_of(pushed(names)) + x.names[1].len +
		x.inner.names[1].len + x.weights[0].n + x.weights[1].n
}

fn assigned_total(names []string) int {
	n := (assigned(names) or { return 0 }).names.len
	x := assigned(names) or { return 0 }
	return n + x.names[1].len + x.text.len + x.inner.names[0].len
}

fn borrowed_total(names []string, w []Weight) int {
	mut n := borrowed(names, w).names.len
	x := borrowed(names, w)
	n += x.weights[2].name.len + x.weights[1].name.len + x.names[1].len + x.text.len
	return n
}

fn shared_total(names []string) int {
	mut p := Pair{}
	mut n := shared(names, mut p).names.len
	return n + p.a.names[0].len + p.b.names[0].len
}

fn sorted_total(names []string) int {
	mut n := sorted(names).len + sorted(names)[1].len
	for v in sorted(names) {
		n += v.len
	}
	for v in weights(names) {
		n += v.name.len * (v.n + 1)
	}
	return n
}

fn main() {
	names := ['a'.repeat(3), 'b'.repeat(4)]
	w := [Weight{'x'.repeat(2), 1}, Weight{'y'.repeat(3), 2}]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += pushed_total(names) + assigned_total(names) + sorted_total(names)
	}
	eprintln('END')
	assert total == 210
	// These values share storage with a parameter or another value, so only the values count.
	for _ in 0 .. 3 {
		assert borrowed_total(names, w) == 15
		assert shared_total(names) == 13
	}
	// A buffer that was freed too early is used again here.
	more := ['p'.repeat(2), 'q'.repeat(3), 'r'.repeat(3), 's'.repeat(4)]
	assert more.len == 4
	assert names == ['aaa', 'bbbb']
	assert w[0].name == 'xx'
	assert w[1].name == 'yyy'
	println('ok')
}
"

fn test_autofree_frees_a_returned_local_that_the_function_changed() {
	root := os.join_path(os.vtmp_dir(), 'autofree_changed_returned_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_changed_returned_local_source) or { panic(err) }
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

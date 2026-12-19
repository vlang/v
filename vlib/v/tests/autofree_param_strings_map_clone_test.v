import os

// A struct argument is freed after the call when the callee keeps only a deep
// copy of it: `f.name.clone()` and `f.features.map(it.clone())`, in a struct
// literal or in a heap copy (`&Func{...}`). It frees as much as a callee that
// keeps nothing.
const autofree_param_strings_map_clone_source = "struct Func {
	name     string
	features []string
}

struct Conn {
mut:
	funcs  []Func
	heaped []&Func
	total  int
}

fn (f Func) heap_clone() &Func {
	return &Func{
		name:     f.name.clone()
		features: f.features.map(it.clone())
	}
}

fn (mut c Conn) count(f Func) {
	c.total += f.features.len
}

fn (mut c Conn) register(f Func) {
	c.funcs << Func{
		name:     f.name.clone()
		features: f.features.map(it.clone())
	}
}

fn (mut c Conn) register_heap(f Func) {
	c.heaped << f.heap_clone()
}

fn main() {
	mut c := Conn{}
	eprintln('BEGIN count')
	for i in 0 .. 3 {
		c.count(Func{'a'.repeat(2), ['x'.repeat(i + 1)]})
	}
	eprintln('END count')
	eprintln('BEGIN register')
	for i in 0 .. 3 {
		c.register(Func{'a'.repeat(2), ['x'.repeat(i + 1)]})
	}
	eprintln('END register')
	eprintln('BEGIN heap')
	for i in 0 .. 3 {
		c.register_heap(Func{'a'.repeat(2), ['y'.repeat(i + 1), 'z']})
	}
	eprintln('END heap')
	assert c.total == 3
	assert c.funcs[2].features == ['xxx']
	assert c.funcs[0].name == 'aa'
	assert c.heaped[1].features == ['yy', 'z']
}
"

// The copy can also take a function value or an element of a scalar array of
// the parameter, and the callee can look the parameter's string up in a map.
// None of them keeps the argument.
const autofree_param_copy_reads_source = "struct Func {
	name     string
	features []string
	ids      []int
	func     fn (int) int = unsafe { nil }
}

struct Kept {
	name     string
	features []string
	first    int
	func     fn (int) int = unsafe { nil }
}

struct Conn {
mut:
	kept  []Kept
	total int
}

fn (mut c Conn) count(f Func) {
	c.total += f.features.len
}

fn (mut c Conn) keep_fn(f Func) {
	c.kept << Kept{
		name:     f.name.clone()
		features: f.features.map(it.clone())
		func:     f.func
	}
}

fn (mut c Conn) keep_elem(f Func) {
	c.kept << Kept{
		name:     f.name.clone()
		features: f.features.map(it.clone())
		first:    f.ids[0]
	}
}

fn (mut c Conn) keep_lookup(f Func, lookup map[string]int) {
	if lookup[f.name] > 1 {
		return
	}
	c.kept << Kept{
		name:     f.name.clone()
		features: f.features.map(it.clone())
	}
}

fn double(x int) int {
	return x * 2
}

fn main() {
	mut c := Conn{}
	lookup := {
		'aa': 1
	}
	eprintln('BEGIN count')
	for i in 0 .. 3 {
		c.count(Func{'a'.repeat(2), ['x'.repeat(i + 1)], [i, i], double})
	}
	eprintln('END count')
	eprintln('BEGIN fn')
	for i in 0 .. 3 {
		c.keep_fn(Func{'a'.repeat(2), ['x'.repeat(i + 1)], [i, i], double})
	}
	eprintln('END fn')
	eprintln('BEGIN elem')
	for i in 0 .. 3 {
		c.keep_elem(Func{'a'.repeat(2), ['x'.repeat(i + 1)], [i, i], double})
	}
	eprintln('END elem')
	eprintln('BEGIN lookup')
	for i in 0 .. 3 {
		c.keep_lookup(Func{'a'.repeat(2), ['x'.repeat(i + 1)], [i, i], double}, lookup)
	}
	eprintln('END lookup')
	assert c.total == 3
	assert c.kept.len == 9
	assert c.kept[2].func(4) == 8
	assert c.kept[5].first == 2
	assert c.kept[8].features == ['xxx']
	assert c.kept[0].name == 'aa'
}
"

// A range of an array of the parameter shares the parameter's buffer, so it is
// not a copy of an element: the kept slices must stay intact.
const autofree_param_range_source = "struct Func {
	name     string
	features []string
	ids      []int
}

struct Kept {
	name     string
	features []string
	rest     []int
}

struct Conn {
mut:
	kept  []Kept
	rests [][]int
}

fn rest_of(f Func) []int {
	return f.ids[1..]
}

fn (mut c Conn) keep_range(f Func) {
	c.kept << Kept{
		name:     f.name.clone()
		features: f.features.map(it.clone())
		rest:     f.ids[1..]
	}
}

fn (mut c Conn) keep_returned_range(f Func) {
	c.rests << rest_of(f)
}

fn main() {
	mut c := Conn{}
	for i in 0 .. 3 {
		c.keep_range(Func{'a'.repeat(2), ['x'.repeat(i + 1)], [i, i + 1, i + 2]})
		c.keep_returned_range(Func{'b'.repeat(2), ['y'], [i * 10, i * 10 + 1]})
	}
	_ := [7, 8, 9, 10].map(it * 3)
	assert c.kept[0].rest == [1, 2]
	assert c.kept[2].rest == [3, 4]
	assert c.kept[1].features == ['xx']
	assert c.rests == [[1], [11], [21]]
	println('range ok')
}
"

fn frees_in(output string, name string) int {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n').count('free ptr:')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_frees_argument_kept_as_deep_copy() {
	for output in run_traced('autofree_param_strings_map_clone', autofree_param_strings_map_clone_source) {
		count := frees_in(output, 'count')
		assert count > 0, output
		assert frees_in(output, 'register') == count, output
		assert frees_in(output, 'heap') == count, output
	}
}

fn test_autofree_frees_argument_read_by_copy() {
	for output in run_traced('autofree_param_copy_reads', autofree_param_copy_reads_source) {
		count := frees_in(output, 'count')
		assert count > 0, output
		assert frees_in(output, 'fn') == count, output
		assert frees_in(output, 'elem') == count, output
		assert frees_in(output, 'lookup') == count, output
	}
}

fn test_autofree_keeps_range_of_argument() {
	for output in run_traced('autofree_param_range', autofree_param_range_source) {
		assert output.contains('range ok'), output
	}
}

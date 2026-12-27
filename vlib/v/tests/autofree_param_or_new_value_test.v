import os

// A function can return its parameter on one path and a new value on another. The caller must
// free its argument and the result on both paths.
const autofree_param_or_new_value_source = "struct Object {
	key   []u8
	text  string
	names []string
mut:
	n int
}

struct Store {
mut:
	last Object
	all  []Object
}

fn pick(o Object, big bool) Object {
	if big {
		return Object{
			key:  [u8(1)]
			text: 'big ' + o.text
		}
	}
	return o
}

fn pick_if(o Object, big bool) Object {
	return if big {
		Object{o.key.clone(), o.text.clone(), o.names.clone(), 5}
	} else {
		o
	}
}

fn (mut s Store) found(o Object, n int) ?Object {
	if n == 0 {
		return none
	}
	if n == 1 {
		return Object{
			text: '\${n} \${o.text}'
			key:  []u8{len: 3}
		}
	}
	s.last = o
	s.all << o
	return o
}

fn (mut s Store) next(names []string, n int) ?Object {
	o := Object{[u8(2), 3], names[0].clone(), names.clone(), 1}
	return s.found(o, n)
}

// The literal can share storage with the parameter, so the rule does not apply.
fn part(o Object, big bool) Object {
	if big {
		return Object{
			text:  o.text
			names: o.names
		}
	}
	return o
}

fn choose(a Object, b Object, n int) !Object {
	if n == 0 {
		return error('none')
	}
	if n == 1 {
		return a
	}
	if n == 2 {
		return b
	}
	return Object{
		text: 'new'
	}
}

fn pick_total(names []string) int {
	o := Object{[u8(2), 3], names[0].clone(), names.clone(), 1}
	mut n := 0
	for big in [true, false] {
		p := pick(o, big)
		q := pick_if(o, big)
		n += p.text.len + p.key.len + q.text.len + q.names.len + q.key.len
		n += pick(o, big).text.len + pick_if(o, big).names.len
		n += pick(Object{[u8(2), 3], names[1].clone(), names.clone(), 1}, big).text.len
		r := pick(pick(o, big), !big)
		n += r.text.len
	}
	return n + o.text.len + o.names[1].len
}

fn found_total(names []string) int {
	mut s := Store{}
	mut n := 0
	for i in 0 .. 4 {
		o := s.next(names, i) or { continue }
		n += o.text.len + o.names.len
	}
	return n + s.last.text.len + s.all[1].names[1].len + s.all.len
}

fn choose_total(names []string) int {
	a := Object{[u8(2), 3], names[0].clone(), names.clone(), 1}
	b := Object{[u8(2), 3], names[1].clone(), names.clone(), 1}
	mut n := 0
	for i in 0 .. 4 {
		o := choose(a, b, i) or { continue }
		n += o.text.len
	}
	return n + a.text.len + b.text.len
}

fn part_total(names []string) int {
	o := Object{[u8(2), 3], names[0].clone(), names.clone(), 1}
	p := part(o, true)
	q := part(o, false)
	return p.names[1].len + q.names[1].len + o.names[1].len
}

fn main() {
	names := ['a'.repeat(3), 'b'.repeat(4)]
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += pick_total(names) + found_total(names) + choose_total(names)
	}
	eprintln('END')
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(3), 'y'.repeat(3), 'z'.repeat(4), 'w'.repeat(4)]
	assert more.len == 4
	assert names == ['aaa', 'bbbb']
	assert total == 345
	// part() can return a part of its parameter, so only the values count.
	assert part_total(names) == 12
	println('ok')
}
"

fn test_autofree_frees_a_parameter_that_only_some_paths_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_or_new_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_or_new_value_source) or { panic(err) }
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

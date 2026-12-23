import os

// With -autofree, assigning to a field whose struct type declares its own `free`
// frees the previous value, as an assignment to a local does.
const autofree_custom_drop_field_assign_source = "module main

union Inner {
mut:
	n i64
	s string
}

// A value with its own destructor, like a tagged union of a number or a string.
struct Value {
	is_text bool
	v       Inner
}

fn text(s string) Value {
	return Value{
		is_text: true
		v:       Inner{
			s: s
		}
	}
}

fn (v Value) clone() Value {
	if v.is_text {
		return text(unsafe { v.v.s }.clone())
	}
	return v
}

@[unsafe]
fn (mut v Value) free() {
	if v.is_text {
		unsafe { v.v.s.free() }
	}
}

struct Slot {
mut:
	value Value
}

struct Pair {
mut:
	prev    Value
	current Value
}

fn (mut p Pair) next(n int) {
	p.prev = p.current
	p.current = text('t'.repeat(n))
}

fn eval(mut slot Slot, n int) int {
	value := text('x'.repeat(n))
	previous := slot.value
	slot.value = value
	result := unsafe { slot.value.v.s }.len
	slot.value = previous
	return result
}

fn moves() int {
	mut p := Pair{}
	for i in 0 .. 3 {
		p.next(i + 1)
	}
	assert unsafe { p.current.v.s } == 'ttt'
	assert unsafe { p.prev.v.s } == 'tt'
	return unsafe { p.current.v.s }.len
}

fn main() {
	mut slot := &Slot{}
	mut n := 0
	eprintln('BEGIN slot')
	for i in 0 .. 3 {
		n += eval(mut slot, i + 1)
	}
	eprintln('END slot')
	eprintln('BEGIN move')
	n += moves()
	eprintln('END move')
	assert n == 9
	assert !slot.value.is_text
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_custom_drop_field_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_field_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_field_assign_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['slot', 'move'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

import os

// These literals store a parameter as a sum type value. The caller still owns the parameter, so the
// literal needs a copy.
const autofree_sum_cast_parameter_field_source = "struct Part {
	tags []string
}

type Any = Part | []string | string

type Outer = Any | int

struct Box {
	value Any
}

struct Shelf {
mut:
	value Any
	list  []Any
	outer Outer
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn box(s string) Box {
	return Box{
		value: Any(s)
	}
}

fn local_box(s string) Box {
	b := Box{
		value: Any(s)
	}
	return b
}

fn box_of_array(list []string) Box {
	return Box{
		value: Any(list)
	}
}

fn box_of_struct(p Part) Box {
	return Box{
		value: Any(p)
	}
}

fn nested(s string) Shelf {
	return Shelf{
		value: Any(s)
		list:  [Any(s)]
		outer: Outer(Any(s))
	}
}

fn size(a Any) int {
	return match a {
		string { a.len }
		[]string { a.len }
		Part { a.tags.len }
	}
}

fn run() int {
	s := text(`s`, 3)
	list := [text(`a`, 2), text(`b`, 2)]
	p := Part{[text(`p`, 2)]}
	mut n := 0
	for _ in 0 .. 3 {
		a := box(s)
		b := local_box(s)
		c := box_of_array(list)
		d := box_of_struct(p)
		f := nested(s)
		n += size(a.value) + size(b.value) + size(c.value) + size(d.value)
		n += size(f.value) + size(f.list[0])
	}
	assert s == 'sss' && list == ['aa', 'bb'] && p.tags == ['pp']
	return n
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 135
	println('ok')
}
"

fn test_autofree_copies_a_parameter_in_a_sum_cast() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_parameter_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_parameter_field_source) or { panic(err) }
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

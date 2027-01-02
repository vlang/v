import os

// A literal that is cast to an alias copies a parameter in it, as a literal without a cast does.
// Without the copy, the literal and the caller both free the string.
const autofree_cast_literal_source = "type Names = []string
type Texts = map[string]string

struct Holder {
	list []string
}

type Hold = Holder

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn names(s string) Names {
	return Names([s])
}

fn texts(s string) Texts {
	return Texts({
		'k': s
	})
}

fn hold(s string) Hold {
	return Hold(Holder{
		list: [s]
	})
}

fn holder(s string) Holder {
	return Holder{
		list: Names([s])
	}
}

fn local(s string) Names {
	list := Names([s])
	return list
}

fn run() int {
	s := text(`s`, 3)
	a := names(s)
	b := texts(s)
	c := hold(s)
	d := holder(s)
	e := local(s)
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 3)]
	assert more == ['zzz', 'yyy']
	assert s == 'sss' && a[0] == 'sss' && b['k'] == 'sss'
	assert c.list[0] == 'sss' && d.list[0] == 'sss' && e[0] == 'sss'
	return a[0].len + b['k'].len + c.list[0].len + d.list[0].len + e[0].len
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 45
	println('ok')
}
"

fn test_autofree_copies_a_parameter_in_a_cast_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_cast_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_cast_literal_source) or { panic(err) }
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

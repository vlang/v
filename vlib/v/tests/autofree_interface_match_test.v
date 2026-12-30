import os

// Each branch of a `match` expression with an interface result gives a value that the result owns.
const autofree_interface_match_source = "interface Shape {
	name() string
}

struct Square {
	text string
}

fn (s Square) name() string {
	return s.text.clone()
}

struct Holder {
	shape Shape
}

fn square(i int) Shape {
	return Square{'square'.repeat(i + 1)}
}

fn show(shape Shape) {
	name := shape.name()
	assert name.len > 0
}

fn pick(h Holder, i int) {
	shape := match i {
		0 { h.shape }
		else { square(i) }
	}
	show(shape)
}

fn choose(h Holder, i int) Shape {
	return match i {
		0 { h.shape }
		else { square(i) }
	}
}

fn returned(h Holder, i int) {
	shape := choose(h, i)
	show(shape)
}

fn nested(k int, i int) {
	h := Holder{square(3)}
	match k {
		1 {
			shape := match i {
				0 { h.shape }
				1 { square(1) }
				else { Shape(Square{'other'.repeat(i)}) }
			}
			show(shape)
		}
		2 {
			show(h.shape)
		}
		else {}
	}
	show(h.shape)
}

fn main() {
	h := Holder{square(1)}
	for i in 0 .. 3 {
		eprintln('BEGIN pick')
		pick(h, i)
		eprintln('END pick')
		eprintln('BEGIN returned')
		returned(h, i)
		eprintln('END returned')
		eprintln('BEGIN nested')
		for k in 1 .. 4 {
			nested(k, i)
		}
		eprintln('END nested')
		name := h.shape.name()
		assert name == 'squaresquare'
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interface_match() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_match_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interface_match_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['pick', 'returned', 'nested'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

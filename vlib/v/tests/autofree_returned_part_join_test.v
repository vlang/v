import os

// `o.keys.join(', ')` in a returned literal is a new string, also if `o.keys` is a field of a
// parameter or of a smart cast sum type.
const autofree_returned_part_join_source = "struct Step {
	text string
	desc string
}

struct Key {
	name string
}

struct Join {
	names []string
	keys  []Key
}

struct Scan {
	name string
}

type Operation = Join | Scan

fn direct(o Join) []Step {
	return [Step{o.names.join(', '), 'direct'}]
}

fn smart(o Operation, n int) []Step {
	if o is Join {
		keys := if n > 0 { o.keys } else { []Key{} }
		text := keys.map(it.name + '!').join(', ')
		copied := o.names.clone()
		return [Step{
			text: text
			desc: copied.map(it + '?').join(', ')
		}]
	}
	return []Step{}
}

// This join() is not the one of an array, and gives the storage of its receiver.
struct Words {
	text string
}

fn (w Words) join(sep string) string {
	return w.text
}

struct Holder {
	words Words
}

fn own(h Holder) []Step {
	return [Step{h.words.join(', '), 'own'}]
}

fn run(o Join, op Operation) int {
	a := direct(o)
	b := smart(op, 1)
	c := smart(op, 0)
	return a[0].text.len + b[0].text.len + b[0].desc.len + c[0].text.len
}

fn main() {
	o := Join{['a'.repeat(2), 'b'.repeat(2)], [Key{'c'.repeat(3)}, Key{'d'.repeat(3)}]}
	op := Operation(o)
	h := Holder{Words{'w'.repeat(3)}}
	eprintln('BEGIN')
	mut t := 0
	for _ in 0 .. 3 {
		t += run(o, op)
	}
	eprintln('END')
	kept := own(h)
	assert t == 72, t.str()
	assert o.names == ['aa', 'bb']
	assert kept[0].text == 'www'
	assert h.words.text == 'www'
	println('ok')
}
"

fn test_autofree_frees_a_returned_array_with_a_join_of_a_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_part_join_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_part_join_source) or { panic(err) }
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

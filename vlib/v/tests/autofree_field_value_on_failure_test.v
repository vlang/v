import os

// A later field of these struct literals can leave the function or the loop. The values of the
// fields before it have no owner yet, so they are freed there.
const autofree_field_value_on_failure_source = "struct Part {
	name string
	tags []string
}

struct Member {
	key  string
	tags []string
	part Part
	size int
}

struct Pair {
	a string
	b string
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn value(i int) !int {
	if i % 3 == 2 {
		return error('bad')
	}
	return i
}

fn maybe(i int) ?int {
	if i % 3 == 1 {
		return none
	}
	return i
}

fn name(i int) !string {
	if i % 3 == 2 {
		return error('bad')
	}
	return text(`v`, i + 1)
}

// The fields before `size` are copies, or new values.
fn copies(i int, tags []string, p Part) !Member {
	key := text(`k`, i + 1)
	return Member{
		key:  key
		tags: tags
		part: p
		size: value(i)! + key.len
	}
}

fn fresh(i int) ?Member {
	return Member{
		key:  text(`k`, i + 1)
		tags: [text(`a`, 2), text(`b`, 2)]
		part: Part{
			name: text(`p`, i + 1)
			tags: [text(`t`, 2)]
		}
		size: maybe(i)?
	}
}

fn pair(i int) !Pair {
	return Pair{
		a: name(i)!
		b: name(i + 1)!
	}
}

// The value of `or` leaves the block or the function.
fn loops(n int) int {
	key := text(`l`, n)
	mut list := []Member{}
	for i in 0 .. n {
		list << Member{
			key:  key
			tags: [text(`m`, i + 1), key]
			size: value(i) or { continue }
		}
	}
	for i in 0 .. n {
		list << Member{
			key:  key
			size: value(i) or { break }
		}
	}
	last := Member{
		key:  key
		size: value(n) or { return list.len }
	}
	return list.len + last.key.len
}

fn run() int {
	tags := [text(`x`, 2), text(`y`, 3)]
	p := Part{
		name: text(`p`, 4)
		tags: [text(`t`, 4)]
	}
	mut n := loops(4) + loops(5)
	for i in 0 .. 6 {
		b := fresh(i) or { Member{} }
		n += b.key.len + b.tags.len + b.part.name.len
		c := pair(i) or { Pair{} }
		n += c.a.len + c.b.len
		a := copies(i, tags, p) or { continue }
		assert a.tags == tags && a.part.name == p.name
		n += a.key.len + a.size
	}
	assert tags == ['xx', 'yyy'] && p.tags == ['tttt']
	return n
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 285
	println('ok')
}
"

fn test_autofree_frees_the_fields_before_a_failure() {
	root := os.join_path(os.vtmp_dir(), 'autofree_field_value_on_failure_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_field_value_on_failure_source) or { panic(err) }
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

import os

// In a `match` branch or an `is` check, a method of the variant is called. If it returns a new
// string, the function that returns that result returns a new string too.
const autofree_smartcast_method_source = "struct Name {
	text string
	list []string
}

struct Null {
	why string
}

type Default = Name | Null

struct Keep {
mut:
	texts []string
}

fn text(c u8, n int) string {
	mut b := []u8{}
	for _ in 0 .. n {
		b << c
	}
	return b.bytestr()
}

fn (n Name) quoted() string {
	return '<' + n.text + '>'
}

fn (n Name) plain() string {
	return n.text
}

fn (o Default) sql() string {
	return match o {
		Name { o.quoted() }
		Null { 'NULL' + o.why }
	}
}

fn (o Default) str() string {
	return match o {
		Name { o.quoted() }
		Null { 'NULL' }
	}
}

fn (o Default) sql_name() string {
	if o is Name {
		return o.quoted()
	}
	return ''
}

// This returns a copy of a part of the variant.
fn (o Default) text() string {
	return match o {
		Name { o.plain() }
		Null { 'NULL' }
	}
}

fn run() int {
	name := Default(Name{ text: text(`n`, 3) })
	empty := Default(Null{ why: text(`w`, 2) })
	mut n := 0
	for o in [name, empty] {
		n += o.sql().len + o.sql_name().len
		text_ := o.str()
		n += text_.len
	}
	return n + 'DEFAULT \${name}'.len
}

fn main() {
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run()
	}
	eprintln('END')
	assert total == 114
	name := Default(Name{
		text: text(`n`, 3)
	})
	mut k := Keep{}
	k.texts << name.text()
	k.texts << name.sql()
	{
		again := name.text()
		assert again == 'nnn'
	}
	// These strings take the memory of a string that was freed too early.
	more := [text(`z`, 3), text(`y`, 2), text(`x`, 3), text(`w`, 5)]
	assert more == ['zzz', 'yy', 'xxx', 'wwwww']
	assert k.texts == ['nnn', '<nnn>'] && name.text() == 'nnn'
	println('ok')
}
"

fn test_autofree_frees_the_result_of_a_method_of_a_smartcast() {
	root := os.join_path(os.vtmp_dir(), 'autofree_smartcast_method_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_smartcast_method_source) or { panic(err) }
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

import os

// With -autofree, a method of a variant can return a new string from a branch of an `if` or a
// `match`, or a local that only holds new strings. A caller that gets it through a `match` in the
// method of the sum type must free it.
const autofree_fresh_string_local_or_branch_source = "fn half(x int) string {
	return '\${x}h'
}

struct Chosen {
	x int
}

fn (n Chosen) text() string {
	t := if n.x > 3 { 'a \${n.x}' } else { 'b \${n.x}' }
	return t
}

struct Matched {
	x int
}

fn (n Matched) text() string {
	return match n.x {
		1 { 'one' }
		1234 { n.x.str() }
		else { 'n \${n.x}' }
	}
}

struct Called {
	x int
}

fn (n Called) text() string {
	return if n.x == 1 { 'one' } else if n.x == 2 { half(1) } else { half(n.x) }
}

struct Changed {
	x int
}

fn (n Changed) text() string {
	mut s := '\${n.x}e5'
	if s.contains('e') {
		parts := s.split('e')
		s = parts[0] + 'e' + parts[1]
	}
	s += '!'
	return s
}

struct Manual {
	x int
}

@[manualfree]
fn (n Manual) text() string {
	s := n.x.str()
	u := s.to_upper()
	unsafe { s.free() }
	return u
}

struct Hexed {
	x int
}

@[manualfree]
fn (n Hexed) text() string {
	text := half(n.x)
	octets := text.bytes()
	digits := octets.hex()
	upper := digits.to_upper()
	unsafe {
		text.free()
		octets.free()
		digits.free()
	}
	return upper
}

struct Kept {
	x int
}

fn (n Kept) text() string {
	s := half(n.x)
	return if n.x == 0 { '0' } else { s }
}

struct Picked {
	x int
}

fn (n Picked) text() string {
	s := half(n.x)
	return match n.x {
		0 { '0' }
		1 { half(2) }
		else { s }
	}
}

type Expr = Chosen | Matched | Called | Changed | Manual | Hexed | Kept | Picked

fn (e Expr) text() string {
	return match e {
		Chosen, Matched, Called, Changed, Manual, Hexed, Kept, Picked { e.text() }
	}
}

type Sub = Label | Number

struct Label {
	s string
}

struct Number {
	n int
}

// The caller does not own this string.
fn (l Label) name() string {
	return l.s
}

fn (n Number) name() string {
	return 'n\${n.n}'
}

fn (s Sub) name() string {
	return 'sub'.repeat(2)
}

struct Field {
	s string
}

fn (f Field) text() string {
	t := if f.s.len == 1 { 'one' } else { f.s }
	return t
}

struct Cast {
	sub Sub
}

// In the branch, this calls Label.name, not Sub.name.
fn (c Cast) text() string {
	sub := c.sub
	return match sub {
		Label { sub.name() }
		Number { 'x' }
	}
}

type Item = Cast | Field

fn (i Item) text() string {
	return match i {
		Cast, Field { i.text() }
	}
}

fn main() {
	exprs := [Expr(Chosen{1234}), Matched{1234}, Called{1234}, Changed{1234}, Manual{1234}, Hexed{1234}, Kept{1234},
		Picked{1234}]
	mut total := 0
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		for e in exprs {
			t := '[\${e.text()}]'
			total += t.len
		}
	}
	eprintln('END')
	assert total == 186
	field := Item(Field{'label '.repeat(2)})
	cast := Item(Cast{Label{'other '.repeat(2)}})
	for _ in 0 .. 3 {
		assert '[\${field.text()}]' == '[label label ]'
		assert '[\${cast.text()}]' == '[other other ]'
	}
	more := ['x'.repeat(12), 'y'.repeat(12)]
	assert more.len == 2
	assert field.text() == 'label label '
	assert cast.text() == 'other other '
	println('ok')
}
"

fn test_autofree_frees_the_new_string_of_a_branch_or_local_that_a_variant_returns() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fresh_string_local_or_branch_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fresh_string_local_or_branch_source) or { panic(err) }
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

import os

// A local whose address an `unsafe` block returns stays valid.
const autofree_unsafe_returned_address_source = "struct Token {
	text string
	line int
}

struct Holder {
	token &Token
	n     int
}

struct Outer {
	token Token
	other string
}

fn alias(n int) &Token {
	own := Token{'moved'.repeat(n), n}
	token := unsafe { &own }
	copy := token
	return copy
}

fn direct(n int) &Token {
	own := Token{'moved'.repeat(n), n}
	return unsafe { &own }
}

fn held(n int) Holder {
	own := Token{'moved'.repeat(n), n}
	token := unsafe { &own }
	return Holder{token, n}
}

fn heldamp(n int) Holder {
	own := Token{'moved'.repeat(n), n}
	return Holder{unsafe { &own }, n}
}

fn field(n int) &Token {
	outer := Outer{Token{'moved'.repeat(n), n}, 'o'.repeat(n)}
	token := unsafe { &outer.token }
	return token
}

fn branch(n int) &Token {
	one := Token{'one'.repeat(n), n}
	two := Token{'two'.repeat(n), n}
	mut token := unsafe { &one }
	if n > 1 {
		token = unsafe { &two }
	}
	return token
}

fn opt(n int) ?&Token {
	own := Token{'moved'.repeat(n), n}
	if n > 7 {
		return none
	}
	token := unsafe { &own }
	return token
}

fn read(n int) int {
	own := Token{'moved'.repeat(n), n}
	token := unsafe { &own }
	return token.text.len
}

fn text(n int) string {
	own := Token{'moved'.repeat(n), n}
	token := unsafe { &own }
	return token.text
}

fn junk(n int) int {
	a := [n, n, n, n, n, n].map(it.str())
	return a.len
}

fn use_number(n int) {
	size := read(n)
	assert size == 5 * n
}

fn main() {
	eprintln('BEGIN number')
	use_number(3)
	eprintln('END number')
	for n in [1, 2] {
		expected := 'moved'.repeat(n)
		first := alias(n)
		second := direct(n)
		third := held(n)
		fourth := heldamp(n)
		fifth := field(n)
		sixth := branch(n)
		seventh := opt(n) or { panic('none') }
		assert junk(n) == 6
		assert first.text == expected && first.line == n
		assert second.text == expected && second.line == n
		assert third.token.text == expected && third.n == n
		assert fourth.token.text == expected && fourth.n == n
		assert fifth.text == expected && fifth.line == n
		assert sixth.text == if n > 1 { 'twotwo' } else { 'one' }
		assert seventh.text == expected && seventh.line == n
	}
	assert text(2) == 'movedmoved'
	missing := opt(8) or { &Token{'none', 0} }
	assert missing.text == 'none'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_unsafe_returned_address() {
	root := os.join_path(os.vtmp_dir(), 'autofree_unsafe_returned_address_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_unsafe_returned_address_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['number'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

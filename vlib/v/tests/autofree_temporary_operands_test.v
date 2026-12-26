import os

// With -autofree, a new string or array that is only an operand of a comparison or `in`,
// the subject of a `match`, or that is only indexed, is freed after that operation.
const autofree_temporary_operands_source = "module main

struct Item {
	name string
}

fn items(n int) []Item {
	return [Item{'a\${n}'}, Item{'b\${n}'}]
}

fn length_text(n int) string {
	return 'made\${n}'
}

fn matched(n int) int {
	match 'x\${n}' {
		'x3' { return 7 }
		else { return 9 }
	}
}

fn matched_value(n int) int {
	return match 'x\${n}' {
		'x3' { 7 }
		else { 9 }
	}
}

fn main() {
	n := 3
	eprintln('BEGIN compare')
	for _ in 0 .. 2 {
		a := 'x\${n}'
		assert 'x\${n}' == 'x3' && 'x3' == 'x\${n}'
		assert a.to_upper() < a.repeat(2)
		mut i := 0
		for 'x\${i}' != 'x2' {
			i++
		}
		assert i == 2
	}
	eprintln('END compare')
	eprintln('BEGIN chained')
	for _ in 0 .. 2 {
		a := 'x\${n}'
		mut hits := 0
		if a.to_upper().to_lower() == 'x3' {
			hits++
		}
		if a.to_upper().to_lower() in ['x3', 'y'] {
			hits++
		}
		assert hits == 2
	}
	eprintln('END chained')
	eprintln('BEGIN membership')
	for _ in 0 .. 2 {
		line := 'a b c\${n}'
		assert 'b' in line.fields() && 'z' !in line.fields()
		assert 'c\${n}' in line.fields()
	}
	eprintln('END membership')
	eprintln('BEGIN subject')
	for _ in 0 .. 2 {
		a := 'x\${n}'
		mut hits := 0
		match a.to_upper() {
			'X3' { hits++ }
			else {}
		}
		k := match a.to_upper() {
			'X1', 'X2' { 1 }
			else { 5 }
		}
		assert hits == 1 && k == 5
		assert matched(n) == 7 && matched(4) == 9 && matched_value(n) == 7
		for i in 0 .. 4 {
			match 'x\${i}' {
				'x1' { continue }
				'x3' { break }
				else {}
			}
		}
	}
	eprintln('END subject')
	eprintln('BEGIN element')
	for _ in 0 .. 2 {
		a := 'x \${n}'
		assert a.fields()[0] == 'x'
		b := a.fields()[1]
		c := items(n)[1]
		assert b == '3' && c.name == 'b3' && items(n)[0].name == 'a3'
	}
	eprintln('END element')
	eprintln('BEGIN length')
	for _ in 0 .. 2 {
		a := length_text(n)
		l := '<\${length_text(n)}>'.len
		paren_len := ('x\${n}').len
		borrowed_len := '\${a}'.len
		assert l == 7 && paren_len == 2 && borrowed_len == 5
		assert a == 'made3'
	}
	eprintln('END length')
	eprintln('BEGIN number')
	for _ in 0 .. 2 {
		if n.str() != '3' {
			panic('number')
		}
	}
	eprintln('END number')
	// The lowering of these gives it a name that the checker does not know.
	pairs := ['a=1', 'b=2']
	upper := 'A'
	assert pairs.any(it.all_before('=').to_upper() == upper)
	assert !pairs.all(it.all_before('=').to_upper() == upper)
	assert pairs.count(it.all_before('=').to_upper() == upper) == 1
	assert pairs.filter(it.all_before('=').to_upper() != upper) == ['b=2']
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_temporary_operands() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_operands_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_operands_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['compare', 'chained', 'membership', 'subject', 'element', 'length', 'number'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

import os

// With -autofree, the result of a struct operator is freed when it is only an operand of
// another operator, a receiver, or an argument that the callee copies. An operand that the
// operator can return is not freed.
const autofree_operator_temporaries_source = "module main

import math.big

struct Num {
	n big.Integer
}

fn new_num(n big.Integer) Num {
	return Num{n}
}

// The method only reads k.
fn (n Num) scaled(k big.Integer) Num {
	return Num{n.n * k}
}

struct Text {
	s string
}

fn (a Text) + (b Text) Text {
	return Text{a.s + b.s}
}

fn (t Text) size() int {
	return t.s.len
}

// The result can be one of the operands.
struct Longest {
	s string
}

fn (a Longest) + (b Longest) Longest {
	return if a.s.len > b.s.len { a } else { b }
}

fn longest(n int) Longest {
	return Longest{'l'.repeat(n)}
}

// The operands belong to the defer body, not to the function that returns a value.
fn text_in_defer(p Text, q Text) int {
	defer {
		assert (p + q + p).size() == 3
	}
	return 1
}

fn integer_in_defer(a big.Integer, b big.Integer, early bool) int {
	defer {
		if early {
			assert (a * b + a).int() == 18
		}
		for i in 0 .. 2 {
			assert (a * b - a).int() - i == 12 - i
		}
	}
	if early { return 1 }
	return 2
}

fn main() {
	l := longest(2) + longest(3) + longest(1)
	churn := ['z'.repeat(3), 'z'.repeat(2)]
	assert l.s == 'lll' && churn.len == 2
	a := big.integer_from_int(3)
	b := big.integer_from_int(5)
	p := Text{'p'.repeat(1)}
	q := Text{'q'.repeat(1)}
	eprintln('BEGIN chain')
	for _ in 0 .. 2 {
		c := a * b + b
		d := (a + b) * (a - b) + (a * a - b)
		assert c.int() == 20 && d.int() == -12
	}
	eprintln('END chain')
	eprintln('BEGIN argument')
	for _ in 0 .. 2 {
		x := new_num(a * b)
		assert x.n.int() == 15
	}
	eprintln('END argument')
	eprintln('BEGIN parameter')
	for _ in 0 .. 2 {
		x := new_num(a)
		y := x.scaled(big.integer_from_int(4))
		assert y.n.int() == 12
	}
	eprintln('END parameter')
	eprintln('BEGIN receiver')
	for _ in 0 .. 2 {
		c := (a * b).neg()
		assert c.int() == -15 && (a * b).int() == 15
	}
	eprintln('END receiver')
	eprintln('BEGIN compare')
	for _ in 0 .. 2 {
		less := a * b > b
		equal := a * b == b * a
		assert less && equal && a * b != a
	}
	eprintln('END compare')
	eprintln('BEGIN struct')
	for _ in 0 .. 2 {
		c := p + q + p
		assert c.s == 'pqp'
	}
	eprintln('END struct')
	eprintln('BEGIN defer')
	assert text_in_defer(p, q) == 1
	assert integer_in_defer(a, b, true) == 1
	assert integer_in_defer(a, b, false) == 2
	eprintln('END defer')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_operator_temporaries() {
	root := os.join_path(os.vtmp_dir(), 'autofree_operator_temporaries_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_operator_temporaries_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['chain', 'argument', 'parameter', 'receiver', 'compare', 'struct', 'defer'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

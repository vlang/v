import arrays.parallel
import os

const autofree_call_result_arg_source = '@[has_globals]
module main

__global kept = []string{}

struct Bag {
mut:
	items []string
}

fn (mut b Bag) add(s string) {
	b.items << s
}

struct Chain {
	identifier string
}

fn ident(i int) !Chain {
	return Chain{"x".repeat(i + 1)}
}

fn upper(s string) !string {
	return s.to_upper()
}

fn g(s string) string {
	return s + "!"
}

fn greet(s string) string {
	return "hi \${s}"
}

fn same(s string) string {
	return "\${s}"
}

fn id(s string) string {
	return s
}

fn keep(s string) {
	kept << s
}

fn forward(s string) {
	keep(s)
}

fn capture(s string) fn () string {
	return fn [s] () string {
		return s
	}
}

fn f(s string) int {
	return s.len
}

fn fails(s string) !int {
	return error(s)
}

fn grow(s string, n int) string {
	mut acc := "\${s}"
	if n > 0 {
		acc += "!"
	}
	return acc
}

type Num = int

type Wrapped = Num

// Every string made here dies here, so its allocations and frees must balance.
fn number_kinds(n int) int {
	mut total := 0
	for i in 0 .. 3 {
		mut a := "\${i + n}"
		a += "!"
		num := Num(i)
		mut b := "\${num}"
		b += "!"
		wrapped := Wrapped(i)
		mut c := "\${wrapped}"
		c += "!"
		ip := &i
		mut d := "\${ip}"
		d += "!"
		vp := voidptr(ip)
		mut e := "\${vp}"
		e += "!"
		total += a.len + b.len + c.len + d.len + e.len
	}
	return total
}

fn numbered(n int) int {
	mut w := "\${n + 1000}"
	w += "!"
	return w.len
}

fn main() {
	x := "ab".repeat(f("x".repeat(2)))
	mut n := 0
	eprintln("BEGIN print")
	println(g(x))
	eprintln("END print")
	eprintln("BEGIN arg")
	n += f(g(x))
	eprintln("END arg")
	eprintln("BEGIN nested")
	n += f(greet(g(x)))
	n += f(upper(g(x)) or { "" })
	eprintln("END nested")
	eprintln("BEGIN concat")
	n += f(x + x)
	n += f("\${x}-\${n}")
	eprintln("END concat")
	eprintln("BEGIN projection")
	n += f(ident(n)!.identifier)
	eprintln("END projection")
	eprintln("BEGIN loop")
	for i in 0 .. 3 {
		if i == 1 {
			continue
		}
		n += f(g(x))
	}
	eprintln("END loop")
	eprintln("BEGIN copied")
	keep(g(x))
	forward(g(x))
	mut b := Bag{}
	b.add(g(x))
	eprintln("END copied")
	eprintln("BEGIN returned_copy")
	y := id(g(x))
	eprintln("END returned_copy")
	eprintln("BEGIN kept")
	c := capture(g(x))
	n += f(same(x))
	n += fails(g(x)) or { err.msg().len }
	z := "\${same(x)}?"
	eprintln("END kept")
	eprintln("BEGIN number")
	n += f("\${n}")
	n += numbered(n)
	eprintln("END number")
	eprintln("BEGIN kinds")
	n += number_kinds(n)
	eprintln("END kinds")
	eprintln("BEGIN grow")
	w := grow(x, 1)
	eprintln("END grow")
	assert y == "abab!"
	assert c() == "abab!"
	assert kept == ["abab!", "abab!"]
	assert b.items == ["abab!"]
	assert z == "abab?"
	assert w == "abab!"
	assert x == "abab"
	println(n)
}
'

fn run_autofree_call_cases(commands [][]string) []os.Result {
	return parallel.amap(commands, fn (args []string) os.Result {
		return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...args])
	}, workers: 2)
}

// A fresh string returned by a call and passed straight to another call is freed
// after that call, when the callee only reads its parameter or stores a copy:
// results of functions that return a concatenation or an interpolation, string
// concatenations and interpolations, the unwrapped result of a call with an `or` block,
// and the struct behind a projected field.
// id returns a clone, so its argument is freed. Captured arguments and values
// kept in errors stay live. A single-part interpolation lowers to the part itself.
fn test_autofree_frees_fresh_call_result_args() {
	root := os.join_path(os.vtmp_dir(), 'autofree_call_result_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_call_result_arg_source)!
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << ['-d', 'trace_free', '-d', 'trace_malloc', ...mode, '-o', output, 'run', source]
	}
	for i, out in run_autofree_call_cases(commands) {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		kinds := out.output.all_after('BEGIN kinds\n').all_before('END kinds\n')
		mut allocs := 0
		for line in kinds.split_into_lines() {
			if line.starts_with('_v_malloc ') || line.starts_with('malloc_noscan ')
				|| line.starts_with('_v_memdup_align ') || line.starts_with('malloc_uncollectable ') {
				allocs++
			}
		}
		assert allocs > 0 && allocs == kinds.count('free ptr:'), '${mode} kinds: ${kinds}'
		for region, expected in {
			'print':         1
			'arg':           1
			'nested':        4
			'concat':        2
			'projection':    1
			'loop':          2
			'copied':        3
			'returned_copy': 1
			'kept':          0
			'number':        3
			'grow':          1
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const autofree_call_result_assert_source = 'fn g(s string) string {
	return s + "!"
}

fn f(s string) int {
	return s.len
}

fn same(s string) string {
	return s
}

fn up(s string) string {
	return s.to_upper()
}

fn main() {
	x := "ab".repeat(f("x".repeat(2)))
	if x.len == 4 {
		assert f(g(x)) == 99
	}
	assert same(up(g(x))) == "no"
}
'

// The call result of a failed assert operand is kept in its own temporary, so the
// assert still reports it after the fresh argument was released.
fn test_autofree_assert_reports_call_result_with_fresh_args() {
	root := os.join_path(os.vtmp_dir(), 'autofree_call_result_assert_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_call_result_assert_source)!
	// The outer call of this operand only borrows a temporary that was already released.
	source2 := os.join_path(root, 'nested.v')
	os.write_file(source2, autofree_call_result_assert_source.replace('if x.len == 4 {',
		'if x.len == 0 {'))!
	results := run_autofree_call_cases([
		['-o', os.join_path(root, 'direct'), 'run', source],
		['-o', os.join_path(root, 'nested'), 'run', source2],
	])
	out, out2 := results[0], results[1]
	assert out.exit_code != 0, out.output
	assert out.output.contains('assert f(g(x)) == 99'), out.output
	assert out.output.contains('left value: f(g(x)) = 5'), out.output
	assert out.output.contains('right value: 99'), out.output
	assert out2.exit_code != 0, out2.output
	assert out2.output.contains('left value: same(up(g(x))) = ABAB!'), out2.output
	assert out2.output.contains('right value: "no" = no'), out2.output
}

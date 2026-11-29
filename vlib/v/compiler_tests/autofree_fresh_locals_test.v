import os

const autofree_fresh_locals_source = 'struct Box {
	name string
}

fn mk(i int) string {
	return "v\${i}"
}

fn mk_nums(n int) []int {
	mut a := []int{cap: 4}
	for i in 0 .. n {
		a << i
	}
	return a
}

fn count(s string) int {
	return s.len
}

fn id(s string) string {
	return s
}

fn interp(i int) int {
	s := "x \${i}"
	return s.len
}

fn concat(x string) int {
	s := x + "!"
	return s.len
}

fn call(i int) int {
	s := mk(i)
	nums := mk_nums(3)
	return s.len + nums.len
}

fn literal(i int) int {
	mut a := [i, i + 1, 0]
	a[2] = i
	return a.len + a[0]
}

fn passed(i int) int {
	s := "p\${i}"
	n := count(s)
	return n + s.len
}

fn in_loop(n int) int {
	mut total := 0
	for i in 0 .. n {
		s := "l\${i}"
		if i == 1 {
			continue
		}
		total += s.len
	}
	return total
}

fn stored(i int) Box {
	s := "d\${i}"
	return Box{
		name: s
	}
}

fn aliased(i int) string {
	s := "a\${i}"
	return id(s)
}

fn sliced(n int) []int {
	a := mk_nums(n)
	return a[1..]
}

fn main() {
	x := "ab".repeat(2)
	eprintln("BEGIN interp")
	assert interp(7) == 3
	eprintln("END interp")
	eprintln("BEGIN concat")
	assert concat(x) == 5
	eprintln("END concat")
	eprintln("BEGIN call")
	assert call(7) == 5
	eprintln("END call")
	eprintln("BEGIN literal")
	assert literal(7) == 10
	eprintln("END literal")
	eprintln("BEGIN passed")
	assert passed(7) == 4
	eprintln("END passed")
	eprintln("BEGIN loop")
	assert in_loop(3) == 4
	eprintln("END loop")
	eprintln("BEGIN stored")
	b := stored(7)
	eprintln("END stored")
	eprintln("BEGIN aliased")
	a := aliased(7)
	eprintln("END aliased")
	eprintln("BEGIN sliced")
	s := sliced(3)
	eprintln("END sliced")
	assert b.name == "d7"
	assert a == "a7"
	assert s == [1, 2]
}
'

// A string or scalar array local that holds fresh storage and is only read in place is
// freed when its function returns. Locals that escape keep their storage.
fn test_autofree_frees_fresh_locals_once() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fresh_locals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fresh_locals_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'interp':  1
			'concat':  1
			'call':    2
			'literal': 1
			'passed':  1
			'loop':    3
			'stored':  0
			'aliased': 0
			// A slice is a view into the local, so the local is left alone.
			'sliced':  0
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const autofree_chain_len = 40

// autofree_chain_source declares `pass_0(s) -> pass_1(s) -> ... -> sink(s)` in caller-first
// order, so the prescan finds the escape in `sink` one link per round.
fn autofree_chain_source() string {
	mut b := []string{}
	b << '__global saved = []string{}'
	for i in 0 .. autofree_chain_len {
		next := if i + 1 == autofree_chain_len { 'sink' } else { 'pass_${i + 1}' }
		b << 'fn pass_${i}(s string) int {\n\treturn ${next}(s)\n}'
	}
	b << 'fn sink(s string) int {\n\tsaved << s\n\treturn s.len\n}'
	b << 'fn chained(i int) int {\n\ts := "c\${i}"\n\treturn pass_0(s)\n}'
	b << 'fn main() {\n\teprintln("BEGIN chained")\n\tassert chained(7) == 2\n\teprintln("END chained")\n\t_ := "zzzzzzzzzzzzzzzzzzzzzzzz".repeat(4)\n\tassert saved == ["c7"]\n}'
	return b.join('\n\n') + '\n'
}

// The parameter summaries start optimistic. When the fixpoint runs out of rounds before the
// escape at the end of a long forwarding chain reaches its first caller, the summaries must
// fall back to "escapes", or the caller frees a string that `sink` kept.
fn test_autofree_unfinished_prescan_keeps_escaping_arguments() {
	root := os.join_path(os.vtmp_dir(), 'autofree_prescan_chain_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_chain_source())!
	for rounds in ['1', '3', ''] {
		os.setenv('V3_TEST_AUTOFREE_PRESCAN_ROUNDS', rounds, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-enable-globals', '-d', 'trace_free', 'run', source])
		os.unsetenv('V3_TEST_AUTOFREE_PRESCAN_ROUNDS')
		assert out.exit_code == 0, 'rounds ${rounds}: ${out.output}'
		trace := out.output.all_after('BEGIN chained\n').all_before('END chained\n')
		assert trace.count('free ptr:') == 0, 'rounds ${rounds}: ${out.output}'
	}
}

// Same-named functions in different modules have separate summaries: only the call to
// the function that keeps its argument leaves the caller's string alone.
fn test_autofree_same_name_functions_in_other_modules() {
	root := os.join_path(os.vtmp_dir(), 'autofree_same_name_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	for dir, src in {
		'alpha':       'module alpha\n\npub fn keep(s string) int {\n\treturn s.len\n}\n'
		'beta':        'module beta\n\n__global beta_saved = []string{}\n\npub fn keep(s string) int {\n\tbeta_saved << s\n\treturn s.len\n}\n\npub fn kept() []string {\n\treturn beta_saved\n}\n'
		'nested/util': 'module util\n\npub fn keep(s string) int {\n\treturn s.len\n}\n'
		'other/util':  'module util\n\n__global other_saved = []string{}\n\npub fn keep(s string) int {\n\tother_saved << s\n\treturn s.len\n}\n\npub fn kept() []string {\n\treturn other_saved\n}\n'
	} {
		os.mkdir_all(os.join_path(root, dir))!
		os.write_file(os.join_path(root, dir, 'mod.v'), src)!
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'same_name'\n}\n")!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import alpha
import beta
import nested.util as nu
import other.util as ou

__global main_saved = []string{}

fn keep(s string) int {
	main_saved << s
	return s.len
}

fn call_main(i int) int {
	s := "m\${i}"
	return keep(s)
}

fn call_alpha(i int) int {
	s := "a\${i}"
	return alpha.keep(s)
}

fn call_beta(i int) int {
	s := "b\${i}"
	return beta.keep(s)
}

fn call_nested(i int) int {
	s := "n\${i}"
	return nu.keep(s)
}

fn call_other(i int) int {
	s := "o\${i}"
	return ou.keep(s)
}

fn main() {
	eprintln("BEGIN main")
	assert call_main(1) == 2
	eprintln("END main")
	eprintln("BEGIN alpha")
	assert call_alpha(2) == 2
	eprintln("END alpha")
	eprintln("BEGIN beta")
	assert call_beta(3) == 2
	eprintln("END beta")
	eprintln("BEGIN nested")
	assert call_nested(4) == 2
	eprintln("END nested")
	eprintln("BEGIN other")
	assert call_other(5) == 2
	eprintln("END other")
	_ := "zzzzzzzzzzzzzzzzzzzzzzzz".repeat(4)
	assert main_saved == ["m1"]
	assert beta.kept() == ["b3"]
	assert ou.kept() == ["o5"]
}
')!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-enable-globals', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	for region, expected in {
		'main':   0
		'alpha':  1
		'beta':   0
		'nested': 1
		'other':  0
	} {
		trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
		assert trace.count('free ptr:') == expected, '${region}: ${out.output}'
	}
}

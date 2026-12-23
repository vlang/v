import arrays.parallel
import os

const autofree_fresh_map_owner_source = r"fn mk() map[string]string {
	mut m := map[string]string{}
	m['a'.repeat(2)] = 'b'.repeat(3)
	return m
}

fn mk_literal() map[string]string {
	return {
		'aa': 'b'.repeat(3)
	}
}

fn local_map() int {
	mut m := map[string]string{}
	m['a'.repeat(2)] = 'b'.repeat(3)
	return m.len
}

fn local_literal() int {
	m := {
		'aa': 'b'.repeat(3)
	}
	return m.len
}

fn fresh_call() int {
	c := mk()
	return c.len
}

fn fresh_literal_call() int {
	c := mk_literal()
	return c.len
}

fn pass_on() map[string]string {
	c := mk()
	return c
}

fn clone_from_pointer(src &map[string]string) int {
	c := src.clone()
	return c.len
}

fn deref_view(src &map[string]string) int {
	c := unsafe { *src }
	return c.len
}

fn release(src &map[string]string) {
	unsafe { src.free() }
}

fn main() {
	eprintln('BEGIN local_map')
	assert local_map() == 1
	eprintln('END local_map')
	eprintln('BEGIN fresh_call')
	assert fresh_call() == 1
	eprintln('END fresh_call')
	eprintln('BEGIN local_literal')
	assert local_literal() == 1
	eprintln('END local_literal')
	eprintln('BEGIN fresh_literal_call')
	assert fresh_literal_call() == 1
	eprintln('END fresh_literal_call')
	eprintln('BEGIN pass_on')
	passed := pass_on()
	eprintln('END pass_on')
	assert passed['aa'] == 'bbb'
	mut m := mk()
	eprintln('BEGIN clone_from_pointer')
	assert clone_from_pointer(&m) == 1
	eprintln('END clone_from_pointer')
	eprintln('BEGIN deref_view')
	assert deref_view(&m) == 1
	assert deref_view(&m) == 1
	eprintln('END deref_view')
	assert m['aa'] == 'bbb'
	eprintln('BEGIN release')
	release(&m)
	eprintln('END release')
	assert m.len == 0
	m['c'.repeat(2)] = 'd'.repeat(2)
	assert m['cc'] == 'dd'
	println('ok')
}
"

// The returned local can hold the caller's storage on some path, so it is not a new map.
const autofree_reassigned_map_source = r"fn use_reassigned(mut src map[string]string) int {
	a := if_reassigned(true, &src)
	b := loop_reassigned(true, &src)
	c := match_reassigned(1, &src)
	d := param_reassigned(true, src)
	mut keep := []map[string]string{}
	e := inserted(mut keep)
	f := prepended(mut keep)
	assert keep.len == 2
	assert keep[0]['aa'] == 'bbb'
	assert keep[1]['aa'] == 'bbb'
	return a.len + b.len + c.len + d.len + e.len + f.len - 2
}

fn inserted(mut keep []map[string]string) map[string]string {
	mut m := {
		'a'.repeat(2): 'b'.repeat(3)
	}
	keep.insert(0, m)
	return m
}

fn prepended(mut keep []map[string]string) map[string]string {
	mut m := {
		'a'.repeat(2): 'b'.repeat(3)
	}
	keep.prepend(m)
	return m
}

fn if_reassigned(b bool, p &map[string]string) map[string]string {
	mut m := map[string]string{}
	if b {
		m = unsafe { *p }
	}
	return m
}

fn loop_reassigned(b bool, p &map[string]string) map[string]string {
	mut m := map[string]string{}
	for _ in 0 .. 1 {
		if b {
			m = unsafe { *p }
			break
		}
	}
	return m
}

fn match_reassigned(n int, p &map[string]string) map[string]string {
	mut m := map[string]string{}
	match n {
		1 { m = unsafe { *p } }
		else {}
	}
	return m
}

fn param_reassigned(b bool, p map[string]string) map[string]string {
	mut m := map[string]string{}
	if b {
		m = unsafe { p }
	}
	return m
}

fn main() {
	mut src := map[string]string{}
	src['a'.repeat(2)] = 'b'.repeat(3)
	assert use_reassigned(mut src) == 4
	assert src['aa'] == 'bbb'
	src['c'.repeat(2)] = 'd'.repeat(2)
	assert src.len == 2
	println('ok')
}
"

fn trace_region(output string, region string) string {
	return output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
}

const map_owner_modes = [['-no-parallel'], []string{}]
const map_owner_compiler = [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
	'-gc', 'none']

fn run_map_owner_commands(commands [][]string) []os.Result {
	return parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
}

// Under -autofree, a map local set from a call that returns a new map (a map literal or a
// local that owns its map) or from `.clone()` owns that map and drops it at scope exit,
// like a map literal local. `unsafe { *p }` copies stay borrows; `unsafe { p.free() }`
// releases a map handed over by pointer (issue #33839).
fn test_autofree_drops_fresh_map_owners() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fresh_map_owner_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fresh_map_owner_source)!
	mut commands := [][]string{}
	for i, mode in map_owner_modes {
		output := os.join_path(root, 'program_${i}')
		args := [...map_owner_compiler, '-d', 'trace_free', ...mode, '-o', output, 'run', source]
		commands << args
	}
	for i, out in run_map_owner_commands(commands) {
		mode := map_owner_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.contains('\nok\n'), '${mode}: ${out.output}'
		frees := fn [out] (region string) int {
			return trace_region(out.output, region).count('free ptr:')
		}
		assert frees('local_map') > 0, '${mode}: ${out.output}'
		assert frees('fresh_call') == frees('local_map'), '${mode}: ${out.output}'
		assert frees('local_literal') > 0, '${mode}: ${out.output}'
		assert frees('fresh_literal_call') == frees('local_literal'), '${mode}: ${out.output}'
		assert frees('pass_on') == 0, '${mode}: ${out.output}'
		assert frees('clone_from_pointer') > frees('local_map'), '${mode}: ${out.output}'
		assert frees('deref_view') == 0, '${mode}: ${out.output}'
		assert frees('release') > 0, '${mode}: ${out.output}'
	}
}

// A map local that some path sets from other storage, or that a call can keep (such as
// `keep.insert(0, m)`), is not a fresh return: the caller must not drop it, and the storage
// stays usable afterwards.
fn test_autofree_keeps_reassigned_map_returns_borrowed() {
	root := os.join_path(os.vtmp_dir(), 'autofree_reassigned_map_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	// Check the summary both before and after the callee bodies are checked.
	caller_source := autofree_reassigned_map_source.all_before('fn inserted(')
	callees := autofree_reassigned_map_source[caller_source.len..]
	for program in [autofree_reassigned_map_source, callees + caller_source] {
		os.write_file(source, program)!
		mut commands := [][]string{}
		mut c_files := []string{}
		for i, mode in map_owner_modes {
			c_file := os.join_path(root, 'generated_${i}.c')
			c_files << c_file
			output := os.join_path(root, 'program_${i}')
			generate := [...map_owner_compiler, ...mode, '-o', c_file, source]
			run := [...map_owner_compiler, ...mode, '-o', output, 'run', source]
			commands << generate
			commands << run
		}
		results := run_map_owner_commands(commands)
		for i, mode in map_owner_modes {
			gen := results[2 * i]
			assert gen.exit_code == 0, '${mode}: ${gen.output}'
			c_code := os.read_file(c_files[i])!
			caller := c_code.all_after('main__use_reassigned(map* src) {').all_before('\n}\n')
			for name in ['a', 'b', 'c', 'd', 'e', 'f'] {
				assert !caller.contains('map__free(&(${name}))'), '${mode}: ${caller}'
			}
			out := results[2 * i + 1]
			assert out.exit_code == 0, '${mode}: ${out.output}'
			assert out.output.contains('ok'), '${mode}: ${out.output}'
		}
	}
}

fn clone_through_pointer(src &map[string]int) map[string]int {
	c := src.clone()
	return c
}

// `.clone()` through a `&map` gives a map value, not a pointer to a temporary.
fn test_map_clone_through_pointer_is_a_map() {
	m := {
		'a': 1
	}
	p := &m
	assert typeof(p.clone()).name == 'map[string]int'
	mut c := clone_through_pointer(p)
	c['b'] = 2
	assert c.len == 2
	mut d := p.clone()
	d['c'] = 3
	assert d.len == 2
	assert m.len == 1
}

// Only one reference level is dereferenced for the receiver, so `&&map` is rejected
// instead of passing a `map**` to `clone()` or `move()`.
fn test_map_clone_through_double_pointer_is_rejected() {
	root := os.join_path(os.vtmp_dir(), 'map_clone_double_pointer_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn count(pp &&map[string]int) int {\n\tc := pp.clone()\n\treturn c.len\n}\n\nfn main() {\n\tm := {\n\t\t'a': 1\n\t}\n\tp := &m\n\tprintln(count(&p))\n}\n")!
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-check', source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('cannot clone a map through `&&map[string]int`: dereference it first'), out.output
	os.write_file(source, "fn count(mut pp &&map[string]int) int {\n\tc := pp.move()\n\treturn c.len\n}\n\nfn main() {\n\tmut m := {\n\t\t'a': 1\n\t}\n\tmut p := &m\n\tprintln(count(mut &p))\n}\n")!
	moved := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-check', source])
	assert moved.exit_code != 0, moved.output
	assert moved.output.contains('cannot move a map through `&&map[string]int`: dereference it first'), moved.output
}

import os

// With -autofree, a function that returns a `match` of new strings, where one branch is a
// call of the function itself, returns a new string, which its caller frees. The function is
// in `main`, and in a module, where the prescan names the call without its module.
const autofree_recursive_string_match_module = "module objid

pub fn object_id(key []u8) string {
	if key.len < 2 {
		return ''
	}
	return match key[0] {
		`B` { object_id(key[1..]) }
		`R` { 'TABLE \${key.len}' }
		else { '' }
	}
}

pub fn total(keys [][]u8) int {
	mut total := 0
	for key in keys {
		id := object_id(key)
		total += id.len
	}
	return total
}
"

const autofree_recursive_string_match_main = "module main

import objid

fn object_id(key []u8) string {
	if key.len < 2 {
		return ''
	}
	return match key[0] {
		`B` { object_id(key[1..]) }
		`R` { 'TABLE \${key.len}' }
		else { '' }
	}
}

fn main() {
	keys := [[u8(`R`), 2], [u8(`B`), `R`, 3], [u8(`B`), `B`, `R`, 5, 6], [u8(`X`), 1]]
	eprintln('BEGIN main')
	mut total := 0
	for key in keys {
		id := object_id(key)
		total += id.len
	}
	eprintln('END main')
	eprintln('BEGIN module')
	module_total := objid.total(keys)
	eprintln('END module')
	assert total == 21
	assert module_total == 21
	println('ok')
}
"

const autofree_same_name_string_module = 'module names

pub struct User {
pub:
	n string
}

pub fn caption(u &User) string {
	return unsafe { u.n }
}
'

// Each `match` or `if` below has a branch that calls something else named like the function
// itself, or like another function that returns new strings. The callee returns a string that
// the user keeps, so the caller must not free it.
const autofree_same_name_string_main = "module main

import names

interface Named {
	title() string
}

struct User {
	n string
}

fn (u &User) label() string {
	return unsafe { u.n }
}

fn (u &User) title() string {
	return unsafe { u.n }
}

fn label(u &User, k int) string {
	return match k {
		0 { u.label() }
		1 { 'k\${k}' }
		else { '' }
	}
}

fn title(u Named, k int) string {
	return if k == 0 { u.title() } else { 'k\${k}' }
}

fn fresh(u &User) string {
	return 'fresh \${u.n.len}'
}

fn borrowed(u &User) string {
	return unsafe { u.n }
}

fn pick(fresh fn (&User) string, u &User, k int) string {
	return if k == 0 { fresh(u) } else { '' }
}

fn pick_self(pick_self fn (&User) string, u &User, k int) string {
	if k == 0 {
		return pick_self(u)
	}
	return ''
}

fn pick_local(u &User, k int) string {
	fns := [borrowed]
	for fresh in fns {
		return match k {
			0 { fresh(u) }
			else { '' }
		}
	}
	return ''
}

fn caption(u &names.User, k int) string {
	return match k {
		0 { names.caption(u) }
		1 { 'k\${k}' }
		else { '' }
	}
}

fn main() {
	u := &User{
		n: 'user-xxxxxxxxxxxxxxx \${arguments().len}'
	}
	m := &names.User{
		n: 'user-xxxxxxxxxxxxxxx \${arguments().len}'
	}
	eprintln('KEPT 0x\${voidptr(u.n.str)}')
	eprintln('KEPT 0x\${voidptr(m.n.str)}')
	eprintln('BEGIN calls')
	mut total := 0
	for _ in 0 .. 3 {
		a := label(u, 0)
		b := title(u, 0)
		c := pick(borrowed, u, 0)
		d := pick_self(borrowed, u, 0)
		e := pick_local(u, 0)
		f := caption(m, 0)
		total += a.len + b.len + c.len + d.len + e.len + f.len
	}
	eprintln('END calls')
	assert total == 18 * u.n.len
	assert u.n.starts_with('user-xxxxxxxxxxxxxxx ')
	assert m.n.starts_with('user-xxxxxxxxxxxxxxx ')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_recursive_string_match() {
	root := os.join_path(os.vtmp_dir(), 'autofree_recursive_string_match_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'objid')) or { panic(err) }
	os.write_file(os.join_path(root, 'objid', 'objid.v'), autofree_recursive_string_match_module) or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), autofree_recursive_string_match_main) or {
		panic(err)
	}
	source := root
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['main', 'module'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_same_name_callee_keeps_borrowed_string() {
	root := os.join_path(os.vtmp_dir(), 'autofree_same_name_string_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'names')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'names', 'names.v'), autofree_same_name_string_module) or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), autofree_same_name_string_main) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', 'run', root])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		calls := region(out.output, 'calls')
		kept := out.output.split_into_lines().filter(it.starts_with('KEPT ')).map(it.all_after(' '))
		assert kept.len == 2, out.output
		for ptr in kept {
			assert !calls.contains('free ptr: ${ptr}'), '${jobs}: ${out.output}'
		}
	}
}

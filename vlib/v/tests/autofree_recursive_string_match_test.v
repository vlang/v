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

module ssa

import os
import v.parser
import v.pref
import v.types

// build_bounds_fixture builds `source` with the given options and returns the
// module, so a test can inspect whether an index check was emitted.
fn build_bounds_fixture(name string, source string, used []string, opts BuildOptions) &Module {
	path := os.join_path(os.vtmp_dir(), 'ssa_bounds_${name}_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut preferences := pref.new_preferences()
	mut p := parser.Parser.new(preferences)
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	mut used_fns := map[string]bool{}
	for fn_name in used {
		used_fns[fn_name] = true
	}
	return build_with_options(a, used_fns, tc, opts)
}

// has_bounds_failure reports whether the function `fn_name` branches to a cold
// bounds-failure block.
fn has_bounds_failure(m &Module, fn_name string) bool {
	for f in m.funcs {
		if f.name != fn_name {
			continue
		}
		for block_id in f.blocks {
			if m.blocks[block_id].name.starts_with('bounds_fail') {
				return true
			}
		}
	}
	return false
}

const unsafe_index_source = 'module main
fn main() {
	a := [1, 2, 3]
	i := a.len + 2
	_ := unsafe { a[i] }
}
'

const direct_array_access_source = 'module main
@[direct_array_access]
fn direct(a []int, i int) int {
	return a[i]
}

fn main() {
	println(direct([1, 2, 3], 4))
}
'

fn test_checked_unsafe_keeps_index_checks_in_unsafe() {
	m := build_bounds_fixture('checked', unsafe_index_source, ['main'], BuildOptions{
		bounds_checks:  true
		checked_unsafe: true
	})
	assert has_bounds_failure(m, 'main')
}

fn test_default_skips_index_checks_in_unsafe() {
	m := build_bounds_fixture('unchecked', unsafe_index_source, ['main'], BuildOptions{
		bounds_checks: true
	})
	assert !has_bounds_failure(m, 'main')
}

fn test_checked_unsafe_keeps_index_checks_in_direct_array_access() {
	m := build_bounds_fixture('direct_checked', direct_array_access_source, ['main', 'direct'],
		BuildOptions{
			bounds_checks:  true
			checked_unsafe: true
		})
	assert has_bounds_failure(m, 'direct')
}

fn test_default_skips_index_checks_in_direct_array_access() {
	m := build_bounds_fixture('direct_unchecked', direct_array_access_source, ['main', 'direct'],
		BuildOptions{
			bounds_checks: true
		})
	assert !has_bounds_failure(m, 'direct')
}

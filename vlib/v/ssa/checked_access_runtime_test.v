module ssa

import os
import v.parser
import v.pref
import v.types

const checked_runtime_array_source = 'module main

fn cu_checked_index(ptr voidptr, index i64, elem_size i64) i64 {
	return index
}

fn main() {
	a := [1, 2, 3, 4]
	_ := a.last()
	_ := a[1..3]
	_ := a[4..]
}
'

fn build_checked_runtime_fixture(name string, opts BuildOptions) &Module {
	path := os.join_path(os.vtmp_dir(), 'ssa_checked_runtime_${name}_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, checked_runtime_array_source) or { panic(err) }
	mut preferences := pref.new_preferences()
	mut p := parser.Parser.new(preferences)
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	return build_with_options(a, map[string]bool{
		'main':             true
		'cu_checked_index': true
	}, tc, opts)
}

fn count_checked_index_calls(m &Module, fn_name string) int {
	for f in m.funcs {
		if f.name != fn_name {
			continue
		}
		mut count := 0
		for block_id in f.blocks {
			for vid in m.blocks[block_id].instrs {
				instr := &m.instrs[m.values[vid].index]
				if instr.op != .call || instr.operands.len == 0 {
					continue
				}
				ref := m.values[instr.operands[0]]
				if ref.kind == .func_ref && ref.name == 'cu_checked_index' {
					count++
				}
			}
		}
		return count
	}
	return -1
}

fn has_block_named(m &Module, fn_name string, block_name string) bool {
	for f in m.funcs {
		if f.name != fn_name {
			continue
		}
		for block_id in f.blocks {
			if m.blocks[block_id].name == block_name {
				return true
			}
		}
	}
	return false
}

fn test_checked_unsafe_instruments_array_get_and_slice() {
	m := build_checked_runtime_fixture('checked', BuildOptions{
		bounds_checks:  true
		checked_unsafe: true
	})
	assert count_checked_index_calls(m, 'array_get') == 1
	assert count_checked_index_calls(m, 'array_slice') == 2
	assert has_block_named(m, 'array_slice', 'array_slice_checked')
	assert has_block_named(m, 'array_slice', 'array_slice_body')
}

fn test_default_does_not_instrument_array_get_and_slice() {
	m := build_checked_runtime_fixture('unchecked', BuildOptions{
		bounds_checks: true
	})
	assert count_checked_index_calls(m, 'array_get') == 0
	assert count_checked_index_calls(m, 'array_slice') == 0
	assert !has_block_named(m, 'array_slice', 'array_slice_checked')
}

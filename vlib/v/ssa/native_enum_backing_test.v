module ssa

import os
import v.parser
import v.pref
import v.transform
import v.types

// build_probe_module parses, checks, transforms and lowers one source file to
// SSA so the tests can inspect the IR without a native backend or a target host.
fn build_probe_module(name string, source string) &Module {
	path := os.join_path(os.vtmp_dir(), 'v_ssa_probe_${name}_${os.getpid()}.v')
	defer {
		os.rm(path) or {}
	}
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, tc)
	return build_with_used(a, map[string]bool{}, tc)
}

// probe_local_alloca_elem_type returns the element type of the only alloca in
// a function, which is the local declared at its start.
fn probe_local_alloca_elem_type(m &Module, fn_name string) TypeID {
	f := m.funcs.filter(it.name == fn_name)[0]
	for block_id in f.blocks {
		for value_id in m.blocks[block_id].instrs {
			instr := m.instrs[m.values[value_id].index]
			if instr.op != .alloca {
				continue
			}
			ptr := m.type_store.types[m.values[value_id].typ]
			assert ptr.kind == .ptr_t
			return ptr.elem_type
		}
	}
	assert false, 'no alloca in ${fn_name}'
	return TypeID(0)
}

fn test_enum_uses_its_declared_backing_type() {
	m := build_probe_module('enum_backing', 'module main
enum Flag as u32 {
	low = 1
	top = 0x8000_0000
}
enum Plain {
	a
	b
}
fn unsigned_backing() bool {
	f := Flag.top
	return f == .top
}
fn default_backing() bool {
	p := Plain.a
	return p == .a
}
')
	unsigned := m.type_store.types[probe_local_alloca_elem_type(m, 'unsigned_backing')]
	assert unsigned.kind == .int_t
	assert unsigned.width == 32
	assert unsigned.is_unsigned
	plain := m.type_store.types[probe_local_alloca_elem_type(m, 'default_backing')]
	assert plain.kind == .int_t
	assert plain.width == 32
	assert !plain.is_unsigned
}

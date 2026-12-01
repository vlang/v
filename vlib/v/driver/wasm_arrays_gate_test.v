module driver

import os
import v.flat
import v.markused
import v.parser
import v.pref
import v.transform
import v.types

// The wasm backend lowers dynamic arrays of primitive and string elements, so the
// driver gate must admit them while still rejecting maps, structs, fixed
// arrays and nested arrays. A rejection here is a hard error before any wasm
// is emitted; an admission it should not make would miscompile silently
// instead, so both directions are pinned.
fn wasm_gate_check(src string) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_gate_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'g.v')
	os.write_file(path, src) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	for d in p.diagnostics {
		assert false, 'DIAG ${d.severity} ${d.file}:${d.line}:${d.column} ${d.message}'
	}
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	// Every aggregate node in the file, so a nested literal reports the outer
	// rejection too rather than only its (supported) inner row.
	mut msgs := []string{}
	for idx, node in a.nodes {
		if node.kind !in [.array_literal, .array_init, .map_init, .struct_init] {
			continue
		}
		mut visited := []bool{len: a.nodes.len}
		if msg := unsupported_backend_node_error(a, &tc, flat.NodeId(idx), 'wasm', true,
			'', false, mut visited) {
			msgs << msg
		}
	}
	return msgs.join(' | ')
}

fn test_wasm_gate_admits_primitive_arrays() {
	assert wasm_gate_check('module main\nfn main() {\n\ta := [1, 2, 3]\n\tprintln(a[0])\n}\n') == ''
	assert wasm_gate_check('module main\nfn main() {\n\tz := []int{len: 4, init: 7}\n\tprintln(z.len)\n}\n') == ''
}

fn test_wasm_gate_admits_string_arrays() {
	assert wasm_gate_check("module main\nfn main() {\n\ta := ['one', 'two']\n\tprintln(a[0])\n}\n") == ''
	assert wasm_gate_check("module main\nfn main() {\n\ta := []string{len: 2, init: 'v'}\n\tprintln(a.len)\n}\n") == ''
}

// Struct literals are admitted when every field has a lowering, which is what
// lets lesson pages with structs run client-side. The rejection direction is
// still pinned: a struct holding a map has no field-wise wasm lowering, so it
// must be refused rather than miscompiled.
fn test_wasm_gate_admits_structs_with_supported_fields() {
	assert wasm_gate_check('module main\nstruct P {\n\tx int\n\ty int\n}\nfn main() {\n\tp := P{\n\t\tx: 1,\n\t\ty: 2\n\t}\n\tprintln(p.x)\n}\n') == ''
	assert wasm_gate_check("module main\nstruct Name {\n\ts string\n}\nstruct P {\n\tname Name\n\tn    int\n}\nfn main() {\n\tp := P{\n\t\tname: Name{\n\t\t\ts: 'a'\n\t\t},\n\t\tn:    2\n\t}\n\tprintln(p.n)\n}\n") == ''
	// A pointer field to a supported struct. V requires a reference field to
	// be initialized, so the literal names it explicitly.
	assert wasm_gate_check('module main\nstruct Leaf {\n\tid int\n}\nstruct P {\n\tleaf &Leaf\n\tn    int\n}\nfn main() {\n\tp := P{\n\t\tleaf: unsafe { nil }\n\t\tn:    2\n\t}\n\tprintln(p.n)\n}\n') == ''
}

fn test_wasm_gate_rejects_maps_structs_fixed_nested() {
	map_msg := wasm_gate_check("module main\nfn main() {\n\tm := {'a': 1}\n\tprintln(m)\n}\n")
	assert map_msg.contains('does not support type')
	// A struct field the backend cannot lower keeps the whole literal
	// rejected: admitting it would silently miscompile the field copy.
	bad_field := wasm_gate_check('module main\nstruct P {\n\tm map[string]int\n}\nfn main() {\n\tp := P{}\n\tprintln(p.m)\n}\n')
	assert bad_field.contains('does not support type'), bad_field
	fixed_msg := wasm_gate_check('module main\nfn main() {\n\ta := [2]int[1, 2]\n\tprintln(a[0])\n}\n')
	assert fixed_msg.contains('does not support type'), fixed_msg
	nested_msg := wasm_gate_check('module main\nfn main() {\n\tm := [[1, 2], [3]]\n\tprintln(m[0][0])\n}\n')
	assert nested_msg.contains('does not support type')
}

fn test_wasm_supported_array_elem() {
	for t in ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'uint', 'f32', 'f64',
		'bool', 'char', 'rune', 'string'] {
		assert wasm_supported_array_elem(flat.source_type_id('[]' + t)), t
	}
	for t in ['', '[]', 'int', 'map[string]int', 'Point', '[2]int', '[][]int', '[][]string', '[]Point',
		' []int', '[]int ', '[] int', '[]builtin.int'] {
		assert !wasm_supported_array_elem(flat.source_type_id(t)), t
	}
}

fn test_wasm_gate_admits_pointer_to_primitive_field() {
	assert wasm_gate_check('module main\nstruct P {\n\tvalue &int\n}\nfn main() {\n\tvalue := 42\n\tp := P{value: &value}\n\tprintln(*p.value)\n}\n') == ''
}

fn test_backend_gate_rejects_power_in_reachable_initializers_and_assignments() {
	for backend in ['wasm', 'arm64'] {
		const_use := if backend == 'wasm' { 'mut value := n\n\tvalue += 1' } else { 'println(n)' }
		global_use := if backend == 'wasm' {
			'mut value := v3_power_global\n\tvalue += 1'
		} else {
			'println(v3_power_global)'
		}
		for fixture, source in {
			'assignment':          'fn main() {\n\tmut value := 2\n\tvalue **= 3\n}\n'
			'enum':                'enum Powered {\n\ta = 2 ** 3\n}\n\nfn main() {\n\tprintln(Powered.a)\n}\n'
			'constant':            'const n = 2 ** 3\n\nfn main() {\n\t${const_use}\n}\n'
			'constant_dependency': 'const base = 2 ** 3\nconst n = base\n\nfn main() {\n\t${const_use}\n}\n'
			'global_dependency':   'const v3_power_base = 2 ** 3\nconst v3_power_const = v3_power_base\n__global v3_power_global int = v3_power_const\n\nfn main() {\n\t${global_use}\n}\n'
		} {
			path := '${fixture}.v'
			mut preferences := pref.new_preferences()
			preferences.backend = backend
			preferences.enable_globals = fixture == 'global_dependency'
			mut p := parser.Parser.new(preferences)
			mut a := p.parse_text(path, source)
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := types.TypeChecker.new(a)
			tc.enable_globals = preferences.enable_globals
			tc.collect(a)
			_ = tc.check_semantics_opt(false)
			assert tc.errors.len == 0, tc.errors.str()
			tc.annotate_types()
			mut used_fns := markused.mark_used(a, &tc)
			// The driver checks source-level wasm operations before transforming them.
			if backend == 'arm64' {
				used_fns = transform.transform_with_used(mut a, &tc, used_fns)
			}
			operator := if fixture == 'assignment' { '**=' } else { '**' }
			diagnostic := unsupported_backend_error(a, &tc, used_fns, backend) or {
				panic('missing ${backend} diagnostic for ${path}')
			}
			assert diagnostic.contains('${path}:'), diagnostic
			assert diagnostic.contains('operator `${operator}` is not supported by the V3 ${backend} backend'), diagnostic
		}
	}
}

fn test_wasm_gate_rejects_array_text_after_storage_escapes() {
	source := $embed_file('../gen/testdata/wasm_shared_array_text.vv').to_string()
	for mutation in ['mut view := unsafe { values[..] }; view[0] = 9', 'change(values)',
		'alias := values; change(alias)'] {
		for print_expr in ['println("\${values}")', 'println(values.str())'] {
			mut preferences := pref.new_preferences()
			preferences.backend = 'wasm'
			mut p := parser.Parser.new(preferences)
			mut a := p.parse_text('array_text.v', source.replace_once('// mutation', mutation).replace_once('// print',
				print_expr))
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := types.TypeChecker.new(a)
			tc.collect(a)
			_ = tc.check_semantics_opt(false)
			assert tc.errors.len == 0, tc.errors.str()
			tc.annotate_types()
			used := markused.mark_used(a, &tc)
			assert unsupported_backend_error(a, &tc, used, 'wasm') == none, mutation
			lowered_used := transform.transform_with_used(mut a, &tc, used)
			diagnostic := unsupported_backend_error(a, &tc, lowered_used, 'wasm') or {
				panic('missing runtime formatting diagnostic for ${mutation}, ${print_expr}')
			}
			assert diagnostic.contains('the V wasm backend does not support runtime value formatting yet'), diagnostic
		}
	}
}

// A Result-typed field (`!T`) lowers like an Option-typed field (`?T`) when
// its payload does: gen.v admits both through the same aggregate path, so the
// driver gate mirrors the Option handling for Result.
fn test_wasm_gate_result_field_with_supported_payload() {
	dir := os.join_path(os.vtmp_dir(), 'wasm_gate_result_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'g.v')
	os.write_file(path, 'module main\nfn main() {}\n') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	for d in p.diagnostics {
		assert false, 'DIAG ${d.severity} ${d.file}:${d.line}:${d.column} ${d.message}'
	}
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	assert wasm_struct_field_supported(&tc, types.ResultType{
		base_type: &types.Type(types.int_)
	}, 0)
	assert wasm_struct_field_supported(&tc, types.OptionType{
		base_type: &types.Type(types.int_)
	}, 0)
	map_payload := types.Map{
		key_type:   &types.Type(types.string_)
		value_type: &types.Type(types.int_)
	}
	assert !wasm_struct_field_supported(&tc, types.ResultType{
		base_type: &types.Type(map_payload)
	}, 0)
	assert !wasm_struct_field_supported(&tc, types.OptionType{
		base_type: &types.Type(map_payload)
	}, 0)
}

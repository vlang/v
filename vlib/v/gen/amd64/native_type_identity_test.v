module amd64

$if linux && amd64 {
	import os
	import v.parser
	import v.pref
	import v.ssa
	import v.transform
	import v.types
}

fn test_native_compiler_metadata_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_compiler_metadata_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		fixtures := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata')
		type_source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'type.v'))!
		identity_source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'types', 'type_interner.v'))!
		assert identity_source.contains('pub fn semantic_type_hash(')
		assert identity_source.contains('pub fn semantic_types_equal(')
		assert identity_source.contains('pub fn (tc &TypeChecker) fn_type(')
		// Run the production semantic hash/equality over the real recursive Type
		// layout; copied inline descriptors no longer have boxed payload identity.
		identity_functions := 'pub fn semantic_type_hash(' + identity_source.all_after('pub fn semantic_type_hash(').all_before('pub fn (tc &TypeChecker) fn_type(')
		cgen := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'cleanc.v'))!
		registration := 'struct FnSignatureRegistration {' +
			cgen.all_after('struct FnSignatureRegistration {').all_before('\n}') + '\n}\n'
		decl := os.read_file(@VEXEROOT + '/vlib/os/os.v') or { panic(err) }
		mkdir_params := decl.all_after('@[params]\npub struct MkdirParams {').all_before('\n}')
		module_source := 'module defaults\n@[params]\npub struct MkdirParams {' + mkdir_params + '\n}\n' + r'
fn C.mkdir(&char, u32) int
pub fn mkdir(path string, params MkdirParams) int {
    return C.mkdir(path.str, params.mode)
}
const default_count = 37
fn initial_count() int { return default_count }
pub struct Inner {
pub:
    count int = initial_count()
    name string = "default"
}
pub type Value = Empty | Pointer
pub struct Empty { dummy_ u8 }
pub struct Pointer {
pub:
    child Value
    count int = 53
}
pub struct Outer {
pub:
    inner Inner
    enabled bool = true
    mode u32 = 0o600
    environment ?string = "VDIFF_CMD"
    missing ?int = none
    recursive Pointer
}
'
		type_declarations := type_source.all_before('// clone_owned_type').all_after('module types').replace('import v.flat', '')
		declarations := type_declarations + '\n' + identity_functions + '\n' + registration.replace('types.Type', 'Type')
		source := os.read_file(os.join_path(fixtures, 'amd64_compiler_metadata.vv'))!
		path := os.join_path(dir, 'main.v')
		callbacks_path := os.join_path(dir, 'callbacks.v')
		defaults_path := os.join_path(dir, 'defaults.v')
		os.write_file(path, source.replace_once('// compiler declarations', declarations))!
		os.cp(os.join_path(fixtures, 'amd64_compiler_metadata_callbacks.vv'), callbacks_path)!
		os.write_file(defaults_path, module_source)!
		for building_v in [false, true] {
			output := os.join_path(dir, 'program_${building_v}')
			mut preferences := pref.new_preferences()
			preferences.backend = 'amd64'
			mut p := parser.Parser.new(preferences)
			mut a := p.parse_files([path, callbacks_path, defaults_path])
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := types.TypeChecker.new(a)
			tc.building_v_fast = building_v
			tc.collect(a)
			if !building_v {
				tc.annotate_types()
			}
			assert tc.errors.len == 0, tc.errors.str()
			if building_v {
				_, _, errors := transform.transform_with_used_opt_config_scoped_workers_checked(mut a, tc, map[string]bool{}, false, true, false, true)
				assert errors.len == 0, errors.str()
			} else {
				transform.transform(mut a, tc)
			}
			m := ssa.build_with_used(a, map[string]bool{}, tc)
			for name in ['execute', 'execute_pointer', 'execute_alias', 'execute_nested',
				'execute_module', 'execute_module_array'] {
				function := m.funcs.filter(it.name == name)[0]
				mut indirect_calls := 0
				for block_id in function.blocks {
					for value_id in m.blocks[block_id].instrs {
						instruction := m.instrs[m.values[value_id].index]
						if instruction.op == .call_indirect {
							indirect_calls++
						}
						if instruction.op == .call {
							callee := m.values[instruction.operands[0]]
							assert callee.name != 'Process.run', name
						}
					}
				}
				assert indirect_calls == 1, name
			}
			mut g := Gen.new(m)
			g.gen()
			g.write_and_link(output)
			for name in ['type_identity', 'array', 'fixed_array', 'sum_guard', 'function_field'] {
				result := os.exec([output, name])
				assert result.exit_code == 0, 'fixture ${name}, building_v=${building_v}: ${result.exit_code}: ${result.output}'
			}
			directory := os.join_path(dir, 'directory_${building_v}')
			result := os.exec([output, 'struct_defaults', directory])
			assert result.exit_code == 0, 'fixture struct_defaults, building_v=${building_v}: ${result.exit_code}: ${result.output}'
			directory_stat := os.stat(directory)!
			assert directory_stat.mode & 0o700 == 0o700
		}
	}
}

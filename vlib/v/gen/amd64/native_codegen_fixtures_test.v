module amd64

import os
import strings
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types

const native_codegen_probe_marker = '__amd64_codegen_probe__:'

const native_codegen_prelude = 'fn C.exit(int)
fn C.puts(&char) int
__global g_main_argc = int(0)
__global g_main_argv = unsafe { nil }
fn arguments() []string { return []string{} }
'

fn test_native_default_preferences_lowered_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_codegen_lowered_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		source := native_codegen_fixture_source('amd64_codegen_lowered.vv') +
			native_codegen_shared_cases('native_map_index.vv')
		// The payload probe exits directly. Keep each lowered probe in its own process.
		groups := ['pointer_array', 'mut_pointer', 'const_map', 'payload_table', 'fixed_array_lengths',
			'many_keys', 'collisions'].map([it])
		m := build_native_codegen_fixtures(dir, source, [
			native_codegen_payload_source(),
			native_codegen_fixture_source('amd64_codegen_templates.vv'),
		], groups,
			pref.new_preferences(), true)!
		run_native_codegen_cases(m, os.join_path(dir, 'program'), groups)
	}
}

fn test_native_amd64_preferences_lowered_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_codegen_layout_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		mut fields := strings.new_builder(8192)
		field_types := ['i64', '[]i64', 'map[string]int', 'u8']
		for i in 0 .. 300 {
			fields.writeln(' field${i} ${field_types[i % 4]}')
		}
		source := native_codegen_fixture_source('amd64_codegen_layout.vv').replace_once('// mixed fields',
			fields.str()) + native_codegen_shared_cases('native_if_string.vv')
		integers := os.read_file(os.join_path(@VMODROOT, 'vlib', 'builtin', 'int.v'))!
		atoi := os.read_file(os.join_path(@VMODROOT, 'vlib', 'strconv', 'atoi.v'))!
		builtin_source := 'module builtin\npub const min_i8' +
			integers.all_after('pub const min_i8').all_before('// str_l returns')
		strconv_source := 'module strconv\nconst int_size = 32\npub fn common_parse_uint2' +
			atoi.all_after('pub fn common_parse_uint2').all_before('// parse_uint is like')
		mut preferences := pref.new_preferences()
		preferences.backend = 'amd64'
		groups := [['integer_limits', 'large_struct', 'parse_uint', 'wide_integer_arithmetic',
			'string_branches', 'pointer_staging']]
		m := build_native_codegen_fixtures(dir, source, [builtin_source, strconv_source], groups,
			preferences, true)!
		constructors := m.funcs.filter(it.name == 'create')
		assert constructors.len == 1
		assert m.type_store.types[constructors[0].typ].fields.len == 301
		assert m.type_size(constructors[0].typ) == 5408
		mut unsigned_division := false
		for f in m.funcs {
			if f.name == 'strconv.common_parse_uint2' {
				for block in f.blocks {
					for value in m.blocks[block].instrs {
						if m.instrs[m.values[value].index].op == .udiv {
							unsigned_division = true
						}
					}
				}
			}
		}
		assert unsigned_division
		run_native_codegen_cases(m, os.join_path(dir, 'program'), groups)
	}
}

fn test_native_untransformed_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_codegen_format_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		source := native_codegen_fixture_source('amd64_codegen_format.vv') +
			native_codegen_shared_cases('native_map_format.vv') +
			native_codegen_shared_cases('native_string_format.vv')
		// Give the map probes fresh process state. Formatting uses local values.
		groups := [
			['fixed_array', 'zero_padding', 'string_formatting', 'float_formatting', 'float_strings',
				'characters', 'constant_interpolation'],
			['pieces'],
			['maps'],
		]
		m := build_native_codegen_fixtures(dir, source, [], groups, pref.new_preferences(), false)!
		run_native_codegen_cases(m, os.join_path(dir, 'program'), groups)
	}
}

fn native_codegen_fixture_source(name string) string {
	return os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', name)) or {
		panic(err)
	}
}

fn native_codegen_shared_cases(name string) string {
	mut source := native_codegen_fixture_source(name).all_after('module main\n').all_before('\nfn main() {')
	for declaration in native_codegen_prelude.trim_space().split_into_lines() {
		source = source.replace_once(declaration + '\n', '')
	}
	return '\n' + source + '\n'
}

fn build_native_codegen_fixtures(dir string, source string, modules []string, groups [][]string, preferences &pref.Preferences, lower bool) !&ssa.Module {
	mut dispatch := strings.new_builder(1024)
	dispatch.writeln(native_codegen_prelude)
	dispatch.writeln('fn main() {\n    args := arguments()\n    if args.len != 2 { C.exit(100) }')
	for group in groups {
		dispatch.writeln('    if args[1] == "${group[0]}" {')
		for name in group {
			if group.len > 1 {
				dispatch.writeln('        C.puts(c"${native_codegen_probe_marker}${name}")')
			}
			dispatch.writeln('        check_${name}()')
		}
		if group.len > 1 {
			dispatch.writeln('        C.puts(c"${native_codegen_probe_marker}end")')
		}
		dispatch.writeln('        return\n    }')
	}
	dispatch.writeln('    C.exit(101)\n}')
	mut paths := []string{cap: modules.len + 1}
	for index, module_source in modules {
		path := os.join_path(dir, 'module_${index}.v')
		os.write_file(path, module_source)!
		paths << path
	}
	main_path := os.join_path(dir, 'main.v')
	os.write_file(main_path, source + '\n' + dispatch.str())!
	paths << main_path
	mut p := parser.Parser.new(preferences)
	mut a := p.parse_files(paths)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	if lower {
		transform.transform(mut a, tc)
	}
	return ssa.build_with_used(a, map[string]bool{}, tc)
}

fn run_native_codegen_cases(m &ssa.Module, output string, groups [][]string) {
	mut g := Gen.new(m)
	g.gen()
	g.write_and_link(output)
	for group in groups {
		result := os.exec([output, group[0]])
		assert result.exit_code == 0, 'fixtures ${group}: ${result.exit_code}: ${result.output}'
		if group.len > 1 {
			started := result.output.split_into_lines().filter(it.starts_with(native_codegen_probe_marker)).map(it.all_after(native_codegen_probe_marker))
			assert started == [...group, 'end'], result.output
		}
	}
}

fn native_codegen_payload_source() string {
	flat_source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat', 'flat.v')) or {
		panic(err)
	}
	allocator_source := os.read_file(os.join_path(@VMODROOT, 'vlib', 'v', 'flat',
		'flat_payload.c.v')) or { panic(err) }
	constants := flat_source.all_after('const node_payload_chunk_bits =').all_before('// canonical_comptime_type_payload')
	table := flat_source.all_after('struct NodePayloadTable {').all_before('__global g_node_payload_table')
	new_table := allocator_source.all_after('fn node_payload_new_table()').all_before('// node_payload_new_chunk')
	new_chunk := allocator_source.all_after('fn node_payload_new_chunk()')
	payload_source := 'module flat\nfn C.calloc(uint, uint) voidptr\nfn C.free(voidptr)\nfn C.v_flat_payload_ptr_get(voidptr, uint) voidptr\nfn C.v_flat_payload_ptr_set(voidptr, uint, voidptr)\nconst node_payload_chunk_bits =' +
		constants + 'struct NodePayloadTable {' + table +
		'fn node_payload_alloc_zeroed(n uint) voidptr { return unsafe { C.calloc(1, n) } }\nfn node_payload_new_table()' +
		new_table + 'fn node_payload_new_chunk()' + new_chunk + r'
pub fn verify() int {
    if sizeof(NodePayloadTable) != 32776 { return 1 }
    mut table := node_payload_new_table()
    defer { unsafe { C.free(table) } }
    mut payloads := [4097]int{}
    for index in 0 .. 4097 {
        payloads[index] = index + 1
        chunk_index := int(table.count) >> node_payload_chunk_bits
        mut chunk := C.v_flat_payload_ptr_get(voidptr(table), uint(chunk_index))
        if chunk == voidptr(0) {
            chunk = node_payload_new_chunk()
            C.v_flat_payload_ptr_set(voidptr(table), uint(chunk_index), chunk)
        }
        C.v_flat_payload_ptr_set(chunk, uint(int(table.count) & node_payload_chunk_mask),
            unsafe { voidptr(&payloads[index]) })
        table.count += 1
    }
    first := C.v_flat_payload_ptr_get(voidptr(table), 0)
    second := C.v_flat_payload_ptr_get(voidptr(table), 1)
    defer {
        unsafe {
            C.free(first)
            C.free(second)
        }
    }
    if first == second || second == voidptr(0) || table.count != 4097 { return 2 }
    if C.v_flat_payload_ptr_get(first, 0) != unsafe { voidptr(&payloads[0]) } { return 3 }
    if C.v_flat_payload_ptr_get(first, 4095) != unsafe { voidptr(&payloads[4095]) } { return 4 }
    if C.v_flat_payload_ptr_get(second, 0) != unsafe { voidptr(&payloads[4096]) } { return 5 }
    if payloads[0] != 1 || payloads[4095] != 4096 || payloads[4096] != 4097 { return 6 }
    return 0
}
'
	return payload_source
}

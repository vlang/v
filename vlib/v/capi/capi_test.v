module capi

import os

fn fixture_dir() string {
	return os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'mockpkg')
}

fn test_sanitize() {
	assert sanitize('metif12.vtls/tls') == 'metif12_vtls_tls'
	assert sanitize('Conn.read') == 'Conn_read'
}

fn test_collect_model() {
	m := collect_model(fixture_dir(), '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	assert m.module_name == 'mockpkg'
	assert m.prefix == 'mockpkg'
	assert m.funcs.len == 2
	assert m.types.len == 2
	assert m.consts.len == 1
	assert m.funcs[0].c_name == 'mockpkg_add'
	assert m.funcs[0].doc == 'add returns the sum of a and b.'
	assert m.is_struct('Client')
	assert m.is_enum('Mode')
}

fn test_vlib_api_shapes() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'vlibshapes')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	code, infos := generate_wrappers(m, mut warnings)
	assert infos.len == 3, 'expected value/size/sizes exports, got ${infos.len}'
	assert code.contains('mut recv := unsafe { *(&Box(self)) }')
	assert code.contains('mut p0_v := []i32{len: p0_len}')
	assert code.contains('sizeof(i32)')
}

fn test_bool_const_getter() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'boolconst')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	code, infos := generate_wrappers(m, mut warnings)
	assert code.contains('fn capi_const_0() bool {')
	assert code.contains('return true')
	assert infos[0].signature == 'bool boolconst_get_flag(void)'
}

fn test_enum_explicit_values() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'enumvals')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	_, infos := generate_wrappers(m, mut warnings)
	res := emit_files(m, infos, EmitOptions{
		out_dir:  os.join_path(os.vtmp_dir(), 'v-capi-enum-test')
		lib_name: 'enumvals'
	}) or {
		assert false, 'emit_files failed: ${err.msg()}'
		return
	}
	_ = res
	h := os.read_file(os.join_path(os.vtmp_dir(), 'v-capi-enum-test', 'enumvals.h')) or {
		assert false, 'header missing'
		return
	}
	assert h.contains('enumvals_Mode_fast = 1,')
	assert h.contains('enumvals_Mode_slow = 5,')
	assert h.contains('enumvals_Mode_medium = 6,')
}

fn test_enum_negative_values() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'enumneg')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	_, infos := generate_wrappers(m, mut warnings)
	res := emit_files(m, infos, EmitOptions{
		out_dir:  os.join_path(os.vtmp_dir(), 'v-capi-enumneg-test')
		lib_name: 'enumneg'
	}) or {
		assert false, 'emit_files failed: ${err.msg()}'
		return
	}
	_ = res
	h := os.read_file(os.join_path(os.vtmp_dir(), 'v-capi-enumneg-test', 'enumneg.h')) or {
		assert false, 'header missing'
		return
	}
	assert h.contains('enumneg_Status_negative = -7,')
	assert h.contains('enumneg_Status_zero = -6,')
	assert h.contains('enumneg_Status_positive = 3,')
}

fn test_enum_flag_values() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'enumflag')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	_, infos := generate_wrappers(m, mut warnings)
	res := emit_files(m, infos, EmitOptions{
		out_dir:  os.join_path(os.vtmp_dir(), 'v-capi-enumflag-test')
		lib_name: 'enumflag'
	}) or {
		assert false, 'emit_files failed: ${err.msg()}'
		return
	}
	_ = res
	h := os.read_file(os.join_path(os.vtmp_dir(), 'v-capi-enumflag-test', 'enumflag.h')) or {
		assert false, 'header missing'
		return
	}
	assert h.contains('enumflag_Perm_read = 1,')
	assert h.contains('enumflag_Perm_write = 2,')
	assert h.contains('enumflag_Perm_execute = 4,')
}

fn test_mut_struct_param_writeback() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'mutparam')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	code, _ := generate_wrappers(m, mut warnings)
	assert warnings.len == 0, warnings.join('\n')
	assert code.contains('defer { unsafe { *(&Counter(p0)) = p0_v } }')
}

fn test_int_abi_sizes() {
	// V `int` is 64-bit on 64-bit targets; the C boundary must use fixed-width
	// 64-bit storage, not 32-bit `int`, to avoid overwriting adjacent memory.
	assert c_decl_type('int', ApiModel{}) or { '' } == 'int64_t'
	assert c_decl_type('i32', ApiModel{}) or { '' } == 'int32_t'
	assert c_decl_type('u8', ApiModel{}) or { '' } == 'uint8_t'
	assert c_elem_type('int') == 'int64_t'
}

fn test_plain_struct_by_value() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'structs')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	code, infos := generate_wrappers(m, mut warnings)
	assert warnings.len == 0, warnings.join('\n')
	assert code.contains('fn capi_export_0(p0 Pair) f64 {')
	assert infos[0].signature == 'double structs_sum(structs_Pair p0)'
	res := emit_files(m, infos, EmitOptions{
		out_dir:  os.join_path(os.vtmp_dir(), 'v-capi-struct-test')
		lib_name: 'structs'
	}) or {
		assert false, 'emit_files failed: ${err.msg()}'
		return
	}
	_ = res
	h := os.read_file(os.join_path(os.vtmp_dir(), 'v-capi-struct-test', 'structs.h')) or {
		assert false, 'header missing'
		return
	}
	assert h.contains('typedef struct structs_Pair {')
	assert h.contains('int64_t a;')
	assert h.contains('bool c;')
}

fn test_custom_error_code() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'errno')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	assert m.funcs[0].error_code == 7
	mut warnings := []string{}
	code, _ := generate_wrappers(m, mut warnings)
	assert code.contains('return 7 }')
}

fn test_slice_return_wrappers() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'slices')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	code, infos := generate_wrappers(m, mut warnings)
	assert warnings.len == 0, warnings.join('\n')
	assert code.contains('out &&u8')
	assert code.contains('out_len &int')
	assert code.contains('capi_rt_slice_copy(')
	assert infos[0].signature == 'int slices_bytes(uint8_t **out, int64_t *out_len)'
	assert infos[1].signature == 'int slices_maybe_bytes(uint8_t **out, int64_t *out_len)'
}

fn test_qualified_wrappers_for_combined_build() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'mockpkg')
	m := collect_model_qualified(dir, 'lib_mock', 'mock') or {
		assert false, 'collect_model_qualified failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	code, infos := generate_wrappers(m, mut warnings)
	assert code.starts_with('module main')
	assert code.contains('mock.add(int(p0), int(p1))')
	assert code.contains('&mock.Client(self)')
	assert infos[0].c_name == 'lib_mock_add'
}

fn test_manual_export_overrides() {
	dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'capi', 'testdata', 'attrs')
	m := collect_model(dir, '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	assert m.funcs.len == 2
	mut names := []string{}
	for f in m.funcs {
		names << f.c_name
	}
	assert 'renamed_sum' in names, names.join(', ')
	assert 'attrprobe_internal' in names, names.join(', ')
	assert 'attrprobe_hidden' !in names, names.join(', ')
}

fn test_generate_wrappers() {
	m := collect_model(fixture_dir(), '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	code, infos := generate_wrappers(m, mut warnings)
	assert warnings.len == 0, warnings.join('\n')
	assert code.contains("@[export: 'mockpkg_add']")
	assert code.contains('fn capi_export_0(p0 i64, p1 i64) i64 {')
	assert code.contains("@[export: 'mockpkg_Client_read']")
	assert code.contains('fn capi_export_1(self voidptr, p1 &u8, p1_len int, out &i64) int {')
	assert code.contains("@[export: 'mockpkg_get_version']")
	assert infos.len == 3
	assert infos[0].signature == 'int64_t mockpkg_add(int64_t p0, int64_t p1)'
}

fn test_emit_artifacts() {
	m := collect_model(fixture_dir(), '') or {
		assert false, 'collect_model failed: ${err.msg()}'
		return
	}
	mut warnings := []string{}
	_, infos := generate_wrappers(m, mut warnings)
	dir := os.join_path(os.vtmp_dir(), 'v-capi-emit-test')
	os.mkdir_all(dir) or {}
	res := emit_files(m, infos, EmitOptions{
		out_dir:  dir
		lib_name: 'mockpkg'
		version:  '1.2.3'
	}) or {
		assert false, 'emit_files failed: ${err.msg()}'
		return
	}
	_ = res
	h := os.read_file(os.join_path(dir, 'mockpkg.h')) or {
		assert false, 'header missing'
		return
	}
	assert h.contains('#define MOCKPKG_VERSION "1.2.3"')
	assert h.contains('int64_t mockpkg_add(int64_t p0, int64_t p1);')
	assert h.contains('typedef struct mockpkg_Client mockpkg_Client;')
	d := os.read_file(os.join_path(dir, 'mockpkg.def')) or {
		assert false, 'def missing'
		return
	}
	assert d.contains('\tmockpkg_add')
	p := os.read_file(os.join_path(dir, 'mockpkg.pc')) or {
		assert false, 'pc missing'
		return
	}
	assert p.contains('Version: 1.2.3')
	assert p.contains('-lmockpkg')
}

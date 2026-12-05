module fastc

import os
import v.cmdexec
import v.flat
import v.pref
import v.scanner
import v.token

fn test_fastc_compound_fixed_array_dimensions_preserve_native_layout() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_compound_dimensions_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'sizing')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "compound_dimensions" }') or { panic(err) }
	os.write_file(os.join_path(root, 'sizing/sizing.v'), 'module sizing\npub const width = 3\n') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), $embed_file('testdata/oracle_compound_dimensions.vv').to_string()) or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.target_libc_headers = true
	prefs.target = pref.target_from('vinix', pref.host_arch()) or { panic(err) }
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
	generated := generate_files([root], prefs) or { panic(err) }
	assert generated.contains('FixedArray_EXPRHEX')
	// A nested default struct must be a braced static initializer, not a C compound literal.
	assert generated.contains('.key_values={.all_deleted=')
	assert !generated.contains('FixedArray_(')
	c_path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'fastc')
	os.write_file(c_path, generated) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-O2', '-fno-strict-aliasing', '-D__vinix__',
		'-o', program, c_path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'compound dimensions work\n', run.output
}

fn test_fastc_compound_fixed_array_dimensions_keep_identifier_safe_markers() {
	for dimension in ['16', 'main__count', '(main__count * main__count)', '((main__count | 2) + 2)',
		'(0x1e + 2)'] {
		typ := fastc_fixed_array_type(dimension, 'u64')
		assert typ.bytes().all(fastc_identifier_byte(it))
		assert fastc_fixed_array_length(typ) or { '' } == dimension
		initializer := fastc_array_initializer_c_type(flat.source_type_id(typ))
		assert initializer.bytes().all(fastc_identifier_byte(it))
	}
}

fn test_fastc_compound_fixed_array_dimension_scanner_keeps_type_boundaries() {
	prefs := pref.new_preferences()
	for source in ['[4]u64', '[count]u64', '[4 * 4]u64', '[(4 + 1) * 2]u8', '[4 * 4][2 + 1]u8',
		r"[$d('capacity', 8)]u64", '[]u64'] {
		file := token.File.unindexed('dimension', source.len)
		mut scan := scanner.new_scanner(prefs, .normal)
		scan.init(file, source)
		first := scan.scan()
		type_id, next := fastc_scan_type(mut scan, first, 'dimension', 'main', map[string]string{},
			map[u32]bool{}, false) or { panic(err) }
		assert next in [.eof, .semicolon]
		if source == '[]u64' {
			assert type_id == flat.source_type_id('Array_u64')
		} else {
			typ := flat.source_type_name(type_id)
			assert typ.starts_with('FixedArray_')
			assert typ.bytes().all(fastc_identifier_byte(it))
		}
	}
	for source in ['[true]u64', '[4 > 2]u64', '[4 && 2]u64', '[call()]u64', '[4 +]u64', '[(4 + 1]u64'] {
		file := token.File.unindexed('dimension', source.len)
		mut scan := scanner.new_scanner(prefs, .normal)
		scan.init(file, source)
		first := scan.scan()
		if _, _ := fastc_scan_type(mut scan, first, 'dimension', 'main', map[string]string{},
			map[u32]bool{}, false) {
			assert false, source
		}
	}
}

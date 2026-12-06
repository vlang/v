module types

import os

fn test_implicit_main_script_with_imported_module() {
	root := os.join_path(os.vtmp_dir(), 'v3_implicit_main_script_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'values'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'script_example' }\n")!
	os.write_file(os.join_path(root, 'values', 'values.v'), 'module values\npub fn answer() int { return 42 }\n')!
	script := os.join_path(root, 'main.v')
	os.write_file(script, 'import values\nprintln(values.answer())\n')!
	for flags in ['', '-no-parallel -nocache'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), 'run', '${script}'])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().ends_with('42'), result.output
	}
	os.write_file(script, 'module example\nimport values\nfn main() { println(values.answer()) }\n')!
	non_main := os.exec([@VEXE, '-check', '${script}'])
	assert non_main.exit_code != 0, non_main.output
	assert non_main.output.contains('project must include a `main` module'), non_main.output
}

fn test_script_statements_after_import_semicolons_are_checked() {
	root := os.join_path(os.vtmp_dir(), 'v3_script_import_semicolons_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'values'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'script_semicolons' }\n")!
	os.write_file(os.join_path(root, 'values', 'values.v'), 'module values\npub fn answer() f64 { return 1.25 }\n')!
	script := os.join_path(root, 'main.v')
	comment_variants := [
		'import values; println(values.answer())\n',
		'import values /* comment ; import values */; println(values.answer())\n',
		'import values; /* comment ; import values */ println(values.answer())\n',
		'import values; /* outer /* nested ; import values */ */ println(values.answer())\n',
		'import values;\n/*\nimport values */ println(values.answer())\n',
		'import values // comment ; import values\nprintln(values.answer())\n',
	]
	other_variants := [
		'import values as v; println(v.answer())\n',
		'import values { answer }; println(answer())\n',
		'import values; value := values.answer(); println(value)\n',
		'import values; marker := "quoted ; import values"; assert marker.len > 0; println(values.answer())\n',
		'import values; marker := r"quoted ; import values"; assert marker.len > 0; println(values.answer())\n',
	]
	mut verified_c := map[string]bool{}
	binary := os.join_path(root, 'serial_import_comments')
	for i, source in [...comment_variants, ...other_variants] {
		os.write_file(script, source)!
		for flags in [[]string{}, ['-no-parallel', '-nocache']] {
			if flags.len > 0 && i < comment_variants.len {
				check_serial_import_comment_script(script, binary, mut verified_c)!
				continue
			}
			result := os.exec([@VEXE, '-no-retry-compilation', ...flags, '-gc', 'none', 'run',
				script])
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == '1.25', result.output
		}
	}
	os.write_file(script, 'import values; value := values.answer(); println(value.missing())\n')!
	invalid := os.exec([@VEXE, '-no-retry-compilation', '-check', script])
	assert invalid.exit_code != 0, invalid.output
	assert invalid.output.contains('missing'), invalid.output
	os.write_file(script, 'import values values\n')!
	malformed_import := os.exec([@VEXE, '-no-retry-compilation', '-check', script])
	assert malformed_import.exit_code != 0, malformed_import.output
	assert malformed_import.output.contains('cannot import multiple modules at a time'), malformed_import.output
	assert !malformed_import.output.contains('unknown ident'), malformed_import.output
}

fn check_serial_import_comment_script(script string, binary string, mut verified_c map[string]bool) ! {
	mut args := [@VEXE, '-no-retry-compilation', '-no-parallel', '-nocache', '-gc', 'none', '-b',
		'c']
	// Use the host libc in both native and C-only invocations.
	$if linux && glibc ? {
		args << '-glibc'
	} $else $if linux && musl ? {
		args << '-musl'
	}
	c_file := '${binary}.c'
	if verified_c.len > 0 {
		generated := os.exec([...args, '-o', c_file, script])
		assert generated.exit_code == 0, generated.output
		// Each spelling exercises parsing. Identical C shares a runtime check.
		if os.read_file(c_file)! in verified_c {
			return
		}
	}
	result := os.exec([...args, '-o', binary, 'run', script])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '1.25', result.output
	verified_c[os.read_file(c_file)!] = true
}

fn test_main_module_requirement_counts_only_the_programs_own_exports() {
	root := os.join_path(os.vtmp_dir(), 'v3_main_module_exports_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	script := os.join_path(root, 'lib.v')
	// With `-d musl`, builtin exports `backtrace` and `data_start`; stbi exports an
	// allocator. Neither makes a module without `main` a library.
	os.write_file(script, 'module example\n\npub fn helper() {}\n')!
	musl := os.exec([@VEXE, '-d', 'musl', '-check', script])
	assert musl.exit_code != 0, musl.output
	assert musl.output.contains('project must include a `main` module'), musl.output
	os.write_file(script, 'module example\n\nimport stbi\n\npub fn helper() stbi.Image {\n\treturn stbi.Image{}\n}\n')!
	stbi := os.exec([@VEXE, '-check', script])
	assert stbi.exit_code != 0, stbi.output
	assert stbi.output.contains('project must include a `main` module'), stbi.output
	// A module that exports functions itself is a library for C code.
	os.write_file(script, "module example\n\n@[export: 'example_answer']\nfn answer() int {\n\treturn 42\n}\n")!
	for flags in [[]string{}, ['-d', 'musl']] {
		exported := os.exec([@VEXE, ...flags, '-check', script])
		assert exported.exit_code == 0, exported.output
	}
}

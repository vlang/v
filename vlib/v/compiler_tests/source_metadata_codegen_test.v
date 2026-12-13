import os
import v.cmdexec
import v.tempname

fn test_debug_flags_select_v_or_c_source_positions() {
	root := os.join_path(os.vtmp_dir(), 'debug_lines_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[noinline]
fn boom(x int) int {
 return 10 / x
}
fn main() {
 println(boom(2))
}
')!
	path := os.real_path(source).replace('\\', '/').replace('"', '\\"')
	for flags in ['-g', '-g -no-parallel', '-cg', ''] {
		output := os.join_path(root, 'main.c')
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-o', output, source])
		assert result.exit_code == 0, result.output
		generated := os.read_file(output)!
		if flags.starts_with('-g') {
			assert generated.contains('#line 2 "${path}"\n'), 'missing V function line directive for ${flags}'
			assert generated.contains('#line 3 "${path}"\n'), 'missing V statement line directive for ${flags}'
			assert generated.contains('#line 1 "<generated>"\n')
		} else {
			assert !generated.contains('#line ')
		}
	}
}

fn test_c_debug_build_keeps_the_source_named_by_debug_information() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_source_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("debug source") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	result := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source])
	assert result.exit_code == 0, result.output
	// The driver names the retained directory after the final executable file.
	dir_prefix := '.${os.base(executable)}.v3cc.'
	dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert dirs.len == 1, dirs.str()
	generated := os.read_file(os.join_path(root, dirs[0], 'src.c'))!
	assert generated.contains('debug source')
	assert !generated.contains('#line ')
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'debug source'
}

fn test_macos_clang_debug_symbols_follow_the_final_binary() {
	$if !macos {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	dwarfdump := os.find_abs_path_of_executable('dwarfdump') or { return }
	_ := os.find_abs_path_of_executable('dsymutil') or { return }
	root := os.join_path(os.vtmp_dir(), 'debug_symbols_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'debug_position.v')
	os.write_file(source, '@[noinline]
fn debug_position() int {
 return 42
}
fn main() {
 println(debug_position())
}
')!
	for flags in ['-g', '-cg'] {
		executable := os.join_path(root, 'program_${flags.all_after('-')}')
		build := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-gc', 'none', '-nocache',
			'-cc', '${clang}', '-o', executable, source])
		assert build.exit_code == 0, build.output
		bundle := executable + '.dSYM'
		assert os.is_dir(bundle), 'missing debug symbols beside ${executable}'
		symbols := os.exec(['${dwarfdump}', '--debug-info', '--name=debug_position', '${bundle}'])
		assert symbols.exit_code == 0, symbols.output
		if flags == '-g' {
			assert symbols.output.contains(os.real_path(source)), symbols.output
		} else {
			assert symbols.output.contains('src.c'), symbols.output
			assert !symbols.output.contains('debug_position.v'), symbols.output
		}
	}
}

fn test_at_mod_codegen_in_named_module() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v3_at_mod_${tempname.unique_token()}')
	os.mkdir(tmp_dir)!
	defer { os.rmdir_all(tmp_dir) or {} }

	module_test_src := os.join_path(tmp_dir, 'v3_at_mod_module_test.v')
	module_test_bin := os.join_path(tmp_dir, 'v3_at_mod_module_test')
	os.write_file(module_test_src,
		"module sample\n\nfn test_at_mod() {\n\tassert @MOD == 'sample'\n}\n")!
	module_test_result := os.exec([@VEXE, module_test_src, '-o', module_test_bin])
	assert module_test_result.exit_code == 0, module_test_result.output
}

fn test_main_pseudo_vars_and_imported_embed() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v3_main_pseudo_embed_${tempname.unique_token()}')
	assets := os.join_path(tmp_dir, 'assets')
	os.mkdir_all(assets)!
	defer { os.rmdir_all(tmp_dir) or {} }
	os.write_file(os.join_path(tmp_dir, 'v.mod'), 'Module { name: "imported_embed" }\n')!
	os.write_file(os.join_path(assets, 'payload.txt'), 'hello')!
	os.write_file(os.join_path(tmp_dir, 'v3_file_line_main.v'),
		"fn file_line() {\n\tgot := @FILE_LINE\n\texpected := 'v3_file_line_main.v:' + @LINE.str()\n\tprintln(got)\n\tprintln(expected)\n}\n")!
	os.write_file(os.join_path(tmp_dir, 'variables.v'), "fn variables() {
	assert @MOD == 'main'
	\$if '@OS' == @OS {
		println('wrong')
	} \$else {
		println('ok')
	}
}
")!
	os.write_file(os.join_path(assets, 'assets.v'), "module assets\n\npub fn message() string {\n\tdata := \$embed_file('payload.txt')\n\treturn data.to_string()\n}\n")!
	os.write_file(os.join_path(tmp_dir, 'imported_embed.v'), "import assets\n\nfn imported_embed() {\n\tassert assets.message() == 'hello'\n}\n")!
	os.write_file(os.join_path(tmp_dir, 'main.v'), "module main

fn main() {
	match arguments()[1] {
		'variables' { variables() }
		'file_line' { file_line() }
		'imported_embed' { imported_embed() }
		else { panic('unknown fixture') }
	}
}
")!
	bin := os.join_path(tmp_dir, 'program')
	compile := os.exec([@VEXE, '-nocache', '-o', bin, tmp_dir])
	assert compile.exit_code == 0, compile.output
	for fixture, expected in {
		'variables':      'ok\n'
		'file_line':      'v3_file_line_main.v:2\nv3_file_line_main.v:3\n'
		'imported_embed': ''
	} {
		run := os.exec([bin, fixture])
		assert run.exit_code == 0, '${fixture}: ${run.output}'
		assert run.output == expected, '${fixture}: ${run.output}'
	}
}

// Both the literal asset path and @FILE resolve beside the source file.
fn test_embed_file_resolves_paths_from_relative_subdir() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v3_embed_file_at_file_codegen_${tempname.unique_token()}')
	os.mkdir_all(os.join_path(tmp_dir, 'sub'))!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	os.write_file(os.join_path(tmp_dir, 'sub', 'payload.txt'), 'hello')!
	src := os.join_path(tmp_dir, 'sub', 'main.v')
	bin := os.join_path(tmp_dir, 'main')
	os.write_file(src, "fn main() {
	payload := \$embed_file('payload.txt')
	assert payload.len == 5
	assert payload.to_string() == 'hello'

	data := \$embed_file(@FILE)
	assert data.len > 0
	assert data.to_string().contains('relative @FILE embed marker')
}

// relative @FILE embed marker
")!
	result := cmdexec.run_in(@VEXE, ['sub/main.v', '-o', bin], tmp_dir)
	assert result.exit_code == 0, result.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
}

// test_prod_embed_file_keeps_bytes_after_source_removed validates that -prod
// embeds do not reload the asset at runtime.
fn test_prod_embed_file_keeps_bytes_after_source_removed() {
	tmp_dir := os.join_path(os.vtmp_dir(), 'v3_prod_embed_file_codegen_${tempname.unique_token()}')
	os.mkdir(tmp_dir)!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	payload := os.join_path(tmp_dir, 'payload.txt')
	os.write_file(payload, 'original payload')!
	src := os.join_path(tmp_dir, 'main.v')
	bin := os.join_path(tmp_dir, 'main')
	os.write_file(src,
		"fn main() {\n\tdata := \$embed_file('payload.txt')\n\tassert data.to_string() == 'original payload'\n}\n")!
	result := os.exec([@VEXE, '-prod', '${src}', '-o', bin])
	assert result.exit_code == 0, result.output
	os.rm(payload)!
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
}

import os
import v.cmdexec

fn test_nested_module_lookup_works_with_relative_paths() {
	wd := os.getwd()
	root_name := '.tmp_relative_nested_module_lookup_${os.getpid()}'
	root := os.join_path(wd, root_name)
	main_path := os.join_path(root, 'main.v')
	rel_main_path := os.join_path(root_name, 'main.v')
	mod_dir := os.join_path(root, 'mod')
	v2_dir := os.join_path(mod_dir, 'v2')
	os.mkdir(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(v2_dir) or { panic(err) }
	os.write_file(main_path,
		'import mod\nimport mod.v2\n\nfn main() {\n\tmod.print_version()\n\tv2.print_version()\n}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(mod_dir, 'mod.v'),
		"module mod\n\nconst version = 'v1'\n\npub fn print_version() {\n\tprintln(mod.version)\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(v2_dir, 'mod.v'),
		"module v2\n\nconst version = 'v2'\n\npub fn print_version() {\n\tprintln(v2.version)\n}\n") or {
		panic(err)
	}
	mut args := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Keep the inferred define order to share the module cache.
			args << ['-glibc', '-gc', 'none']
		}
	}
	args << ['run', rel_main_path]
	res := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code == 0, res.output
	assert res.output.replace('\r\n', '\n').trim_space() == 'v1\nv2'
}

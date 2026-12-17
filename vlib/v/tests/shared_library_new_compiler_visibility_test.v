import os
import v.tempname
import v.cmdexec

fn test_new_compiler_shared_library_exports_only_tagged_functions() {
	if os.user_os() != 'linux' {
		return
	}
	vexe := @VEXE
	job := os.getenv('GITHUB_JOB')
	mut shared_args := ['-nocache', '-enable-globals', '-shared']
	if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
		// These builds only check exported symbols and native linkage.
		shared_args << ['-d', 'no_segfault_handler']
	}
	// The debug build checks the default GC and can reuse the shard's libc choice.
	debug_env := {
		'VFLAGS': if job == 'sanitize-memory-clang' { '-d glibc' } else { '' }
	}
	// Native optimizer and version-script probes can also use the no-GC mode.
	no_gc_job := job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc']
	visibility_vflags := if no_gc_job {
		'-gc none -d glibc'
	} else {
		''
	}
	visibility_env := {
		'VFLAGS': visibility_vflags
	}
	workdir := os.join_path(os.vtmp_dir(), 'v_new_shared_visibility_${tempname.unique_token()}')
	os.mkdir_all(workdir)!
	defer {
		os.rmdir_all(workdir) or {}
	}
	dep_src := os.join_path(workdir, 'dep.c')
	dep_obj := os.join_path(workdir, 'dep.o')
	os.write_file(dep_src, 'int mylib_direct_object_symbol(void) { return 7; }\n')!
	dep_build := cmdexec.run('cc', ['-fPIC', '-c', dep_src, '-o', dep_obj])
	assert dep_build.exit_code == 0, dep_build.output
	lib_src := os.join_path(workdir, 'mylib.v')
	os.write_file(lib_src, [
		'module mylib',
		'',
		'#flag ${dep_obj}',
		'',
		"@[export: 'mylib_counter']",
		'__global counter = 7',
		'',
		'@[noinline]',
		'fn helper(x int) int {',
		'\treturn x * 2',
		'}',
		'',
		'@[noinline]',
		'pub fn public_helper(x int) int {',
		'\treturn helper(x) + 1',
		'}',
		'',
		"@[export: 'mylib_compute']",
		'pub fn compute(x int) int {',
		'\treturn public_helper(x)',
		'}',
		'',
		"@[export: 'mylib_private_export']",
		'fn private_export(x int) int {',
		'\treturn helper(x)',
		'}',
		'',
	].join('\n'))!
	host_src := os.join_path(workdir, 'host.c')
	os.write_file(host_src, [
		'int mylib_compute(int);',
		'int mylib_private_export(int);',
		'extern long long mylib_counter;',
		'int main(void) {',
		'\treturn mylib_compute(21) != 43 || mylib_private_export(21) != 42 || mylib_counter != 7;',
		'}',
		'',
	].join('\n'))!
	for is_prod in [false, true] {
		mode := if is_prod { 'prod' } else { 'debug' }
		lib_out := os.join_path(workdir, 'libmylib_${mode}')
		lib_so := '${lib_out}.so'
		// Exercise the default compiler choice and a directly linked native object.
		mut args := shared_args.clone()
		if is_prod {
			// Exercise visibility with an optimizing C compiler at a lower compile cost.
			args << ['-prod', '-no-prod-options', '-cflags', '-O1']
		}
		args << ['-o', lib_out, lib_src]
		build := cmdexec.run_in_merged_with_env(vexe, args, '', if is_prod {
			visibility_env
		} else {
			debug_env
		})
		assert build.exit_code == 0, build.output
		assert os.is_file(lib_so)
		for name in os.ls(workdir)! {
			assert !name.starts_with('.libmylib_${mode}.so.v3cc.'), name
		}
		nm := cmdexec.run('nm', ['-D', '--defined-only', '--format=posix', lib_so])
		assert nm.exit_code == 0, nm.output
		mut symbols := []string{}
		for line in nm.output.split_into_lines() {
			fields := line.fields()
			if fields.len > 0 {
				symbols << fields[0]
			}
		}
		symbols.sort()
		assert symbols == ['mylib_compute', 'mylib_counter', 'mylib_private_export'], '${mode}:\n${nm.output}'
		// Hidden implementation symbols must remain callable from the exported
		// wrappers; checking nm alone would not verify the library's behavior.
		host_bin := os.join_path(workdir, 'host_${mode}')
		// Check both a direct link and lookup by library name.
		library_args := if is_prod {
			[lib_so, '-Wl,-rpath,${workdir}']
		} else {
			['-L${workdir}', '-lmylib_${mode}']
		}
		link := cmdexec.run('cc', [host_src, ...library_args, '-o', host_bin])
		assert link.exit_code == 0, link.output
		run := if is_prod {
			cmdexec.run(host_bin, [])
		} else {
			cmdexec.run_in_merged_with_env(host_bin, [], '', {
				'LD_LIBRARY_PATH': workdir
			})
		}
		assert run.exit_code == 0, run.output
	}
	project_dir := os.join_path(workdir, 'generated')
	project_env := {
		'VFLAGS': if no_gc_job { '-gc none' } else { '' }
	}
	generated := cmdexec.run_in_merged_with_env(vexe, [...shared_args, '-generate-c-project',
		project_dir, lib_src], '', project_env)
	assert generated.exit_code == 0, generated.output
	assert os.is_file(os.join_path(project_dir, 'exports.map'))
	build_command := os.read_file(os.join_path(project_dir, 'build_command.txt'))!
	assert build_command.contains('--version-script')
	project_build := cmdexec.run('sh', [os.join_path(project_dir, 'build.sh')])
	assert project_build.exit_code == 0, project_build.output
	project_nm := cmdexec.run('nm', ['-D', '--defined-only', '--format=posix',
		os.join_path(project_dir, 'mylib')])
	assert project_nm.exit_code == 0, project_nm.output
	assert project_nm.output.contains('mylib_compute'), project_nm.output
	assert !project_nm.output.contains('mylib_direct_object_symbol'), project_nm.output
	user_script := os.join_path(workdir, 'user.map')
	os.write_file(user_script, 'V1 { global: mylib_compute; local: *; };\n')!
	user_out := os.join_path(workdir, 'libmylib_user')
	user_build := cmdexec.run_in_merged_with_env(vexe, [...shared_args, '-ldflags',
		'-Wl,--version-script,${user_script}', '-o', user_out, lib_src], '', visibility_env)
	assert user_build.exit_code == 0, user_build.output
	user_nm := cmdexec.run('nm', ['-D', '--defined-only', '--format=posix', '${user_out}.so'])
	assert user_nm.exit_code == 0, user_nm.output
	assert user_nm.output.contains('mylib_compute'), user_nm.output
	assert !user_nm.output.contains('mylib_counter'), user_nm.output
	env_out := os.join_path(workdir, 'libmylib_cflags')
	env_build := cmdexec.run_in_merged_with_env(vexe, [...shared_args, '-o', env_out, lib_src], '', {
		'VFLAGS': visibility_vflags
		'CFLAGS': '-Wl,--version-script,${user_script}'
	})
	assert env_build.exit_code == 0, env_build.output
	env_nm := cmdexec.run('nm', ['-D', '--defined-only', '--format=posix', '${env_out}.so'])
	assert env_nm.exit_code == 0, env_nm.output
	assert env_nm.output.contains('mylib_compute'), env_nm.output
	assert !env_nm.output.contains('mylib_counter'), env_nm.output
}

fn test_compatible_c_function_returns_follow_each_calling_module() {
	root := os.join_path(os.vtmp_dir(), 'c_fn_module_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.cp_all(os.join_path(@DIR, 'testdata', 'c_fn_module_returns'), root, true)!
	source := os.join_path(root, 'main.v')
	original := os.read_file(source)!
	assert original.contains('import typed\nimport opaque')
	executable := os.join_path(root, $if windows { 'probe.exe' } $else { 'probe' })
	mut compiler := [@VEXE, '-gc', 'none', '-cc', @CCOMPILER]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Keep the inferred define order to share the module cache.
			compiler << '-glibc'
		}
	}
	for reverse in [false, true] {
		os.write_file(source, if reverse {
			original.replace('import typed\nimport opaque', 'import opaque\nimport typed')
		} else {
			original
		})!
		for no_cache in [false, true] {
			mut args := [...compiler, '-o', executable]
			if no_cache { args << '-nocache' }
			args << root
			built := os.exec(args)
			assert built.exit_code == 0, built.output
			executed := os.exec([executable])
			assert executed.exit_code == 0, executed.output
			assert executed.output.trim_space() == 'ok', executed.output
		}
	}
}

module pref

import os

// test_detect_vroot_from_subdir validates detect vroot from subdir behavior in v3 tests.
fn test_detect_vroot_from_subdir() {
	vroot := @VMODROOT
	v_dir := os.join_path(vroot, 'vlib', 'v3')
	assert detect_vroot_from(v_dir) == vroot
}

// test_detect_vroot_from_binary_path validates this v3 regression case.
fn test_detect_vroot_from_binary_path() {
	vroot := @VMODROOT
	v_bin := os.join_path(vroot, 'vlib', 'v3', 'v3')
	assert detect_vroot_from(v_bin) == vroot
}

fn test_get_module_path_resolves_alias_and_submodule() {
	root := os.join_path(os.temp_dir(), 'v_pref_module_alias_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	modules_dir := os.join_path_single(root, 'modules')
	canonical_dir := os.join_path_single(modules_dir, 'canonical')
	os.mkdir_all(os.join_path_single(canonical_dir, 'sub')) or { panic(err) }
	os.mkdir_all(os.join_path_single(modules_dir, 'legacy')) or { panic(err) }
	os.write_file(os.join_path_single(root, 'v.mod'), "Module { name: 'alias_test' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path_single(canonical_dir, 'canonical.v'), 'module canonical\n') or {
		panic(err)
	}
	os.write_file(os.join_path(canonical_dir, 'sub', 'sub.v'), 'module sub\n') or { panic(err) }
	os.write_file(os.join_path(modules_dir, 'legacy', 'alias.v'),
		"@[alias: '@VMODROOT/modules/canonical'] module legacy\n") or { panic(err) }
	main_file := os.join_path_single(root, 'main.v')
	os.write_file(main_file, 'module main\n') or { panic(err) }
	prefs := new_preferences()
	assert prefs.get_module_path('modules.legacy', main_file) == os.real_path(canonical_dir)
	assert prefs.get_module_path('modules.legacy.sub', main_file) == os.real_path(os.join_path_single(canonical_dir,
		'sub'))
}

fn test_get_module_path_resolves_base_url_submodule() {
	root := os.join_path(os.vtmp_dir(), 'v_pref_base_url_submodule_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	foo_dir := os.join_path_single(root, 'foo')
	src_dir := os.join_path_single(foo_dir, 'src')
	bar_dir := os.join_path_single(src_dir, 'bar')
	os.mkdir_all(bar_dir) or { panic(err) }
	cmd_dir := os.join_path_single(foo_dir, 'cmd')
	os.mkdir_all(cmd_dir) or { panic(err) }
	os.write_file(os.join_path_single(foo_dir, 'v.mod'), "Module {\n\tname: 'foo'\n\tbase_url: 'src'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path_single(src_dir, 'foo.v'), 'module foo\n') or { panic(err) }
	os.write_file(os.join_path_single(bar_dir, 'bar.v'), 'module bar\n') or { panic(err) }
	entry_file := os.join_path_single(cmd_dir, 'use.v')
	os.write_file(entry_file, 'module main\n') or { panic(err) }
	prefs := new_preferences()
	assert prefs.get_module_path('foo', entry_file) == os.real_path(foo_dir)
	assert prefs.get_module_path('foo.bar', entry_file) == os.real_path(bar_dir)
}

fn test_cache_recovery_sentinel_is_hidden_from_compiled_programs() {
	name := 'V3_INTERNAL_CACHE_RECOVERY'
	previous := os.getenv_opt(name)
	os.setenv(name, '1', true)
	defer {
		if value := previous {
			os.setenv(name, value, true)
		} else {
			os.unsetenv(name)
		}
	}
	assert macos_v_caller_env_value(name) == ''
	assert name !in macos_v_caller_environment()
}

fn test_internal_force_source_is_private_and_preserves_caller_controls() {
	name := 'V3_INTERNAL_CACHE_FORCE_SOURCE'
	previous := os.getenv_opt(name)
	previous_caller := os.getenv_opt('V3_CACHE_FORCE_SOURCE')
	previous_trace := os.getenv_opt('V3_CACHE_TRACE')
	defer {
		if value := previous {
			os.setenv(name, value, true)
		} else {
			os.unsetenv(name)
		}
		if value := previous_caller {
			os.setenv('V3_CACHE_FORCE_SOURCE', value, true)
		} else {
			os.unsetenv('V3_CACHE_FORCE_SOURCE')
		}
		if value := previous_trace {
			os.setenv('V3_CACHE_TRACE', value, true)
		} else {
			os.unsetenv('V3_CACHE_TRACE')
		}
	}
	os.setenv(name, '1', true)
	os.setenv('V3_CACHE_TRACE', '1', true)
	for caller in ['caller-control', '1', ''] {
		os.setenv('V3_CACHE_FORCE_SOURCE', caller, true)
		environment := macos_v_caller_environment()
		assert macos_v_caller_env_value(name) == ''
		assert name !in environment
		assert macos_v_caller_env_value('V3_CACHE_FORCE_SOURCE') == caller
		// On Windows, setting a variable to an empty value removes it.
		caller_present := $if windows { caller != '' } $else { true }
		assert ('V3_CACHE_FORCE_SOURCE' in environment) == caller_present
		if caller_present {
			assert environment['V3_CACHE_FORCE_SOURCE'] == caller
		}
		assert macos_v_caller_env_value('V3_CACHE_TRACE') == '1'
		assert environment['V3_CACHE_TRACE'] == '1'
	}
	os.unsetenv('V3_CACHE_FORCE_SOURCE')
	assert macos_v_caller_env_value('V3_CACHE_FORCE_SOURCE') == ''
	assert 'V3_CACHE_FORCE_SOURCE' !in macos_v_caller_environment()
}

fn test_alias_vmod_root_stops_at_project_boundaries() {
	root := os.join_path(os.vtmp_dir(), 'v_pref_alias_boundary_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	parent := os.join_path(root, 'parent')
	project := os.join_path(parent, 'project')
	alias_dir := os.join_path(project, 'legacy')
	target_dir := os.join_path(parent, 'canonical')
	os.mkdir_all(alias_dir)!
	os.mkdir_all(target_dir)!
	os.write_file(os.join_path(parent, 'v.mod'), "Module { name: 'parent' }\n")!
	os.write_file(os.join_path(target_dir, 'canonical.v'), 'module canonical\n')!
	os.write_file(os.join_path(alias_dir, 'alias.v'),
		"@[alias: '@VMODROOT/canonical'] module legacy\n")!
	resolved_before := resolve_module_alias_path(project, 'legacy') or {
		panic('alias did not resolve before the boundary was added')
	}
	assert resolved_before == os.real_path(target_dir)

	for marker in [module_search_stop_marker, '.git', '.hg', '.svn'] {
		marker_path := os.join_path(project, marker)
		os.write_file(marker_path, '')!
		if resolved := resolve_module_alias_path(project, 'legacy') {
			assert false, 'alias escaped ${marker}: ${resolved}'
		}
		os.rm(marker_path)!
	}
}

// test_detect_vroot_from_outside_a_checkout pins the twin of the driver walk in
// https://github.com/vlang/v/issues/28583: the walk must reach a filesystem
// root rather than the relative `.` that `os.dir` returns for a bare Windows
// drive, which would otherwise match the current directory.
fn test_detect_vroot_from_outside_a_checkout() {
	outside := os.join_path(os.vtmp_dir(), 'v_pref_outside_${os.getpid()}', 'a', 'b')
	os.mkdir_all(outside) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(os.dir(outside))) or {}
	}
	cwd := os.getwd()
	os.chdir(@VMODROOT) or { panic(err) }
	defer {
		os.chdir(cwd) or {}
	}
	detected := detect_vroot_from(os.join_path(outside, 'hello.v'))
	assert detected != '.'
	if detected.len > 0 {
		assert os.is_dir(os.join_path(detected, 'vlib', 'builtin'))
	}
}

// A `modules` directory is not a lookup root: what it holds is `modules.<name>`,
// even to the files inside it. A directory carrying a `v.mod` is a project root
// whatever it is named, though, and this walk is all some callers have -- the
// FastC backend asks here directly, without a project-root probe of its own.
fn test_get_module_path_skips_a_modules_namespace_but_not_a_project_root() {
	root := os.join_path(os.vtmp_dir(), 'v_pref_modules_root_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	// A project whose own root happens to be named `modules`, with its entry file
	// a directory further down.
	project_root := os.join_path(root, 'checkout', 'modules')
	entry_dir := os.join_path(project_root, 'src')
	root_module := os.join_path(project_root, 'foo')
	os.mkdir_all(entry_dir) or { panic(err) }
	os.mkdir_all(root_module) or { panic(err) }
	os.write_file(os.join_path(project_root, 'v.mod'), "Module { name: 'modules' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path(root_module, 'foo.v'), 'module foo\n') or { panic(err) }
	entry_file := os.join_path(entry_dir, 'main.v')
	os.write_file(entry_file, 'module main\n') or { panic(err) }

	// The old namespace level: a project holding modules in `modules/`, one of
	// them importing another.
	legacy_root := os.join_path(root, 'legacy')
	legacy_namespace := os.join_path(legacy_root, 'modules')
	legacy_importer_dir := os.join_path(legacy_namespace, 'foo')
	legacy_neighbour := os.join_path(legacy_namespace, 'bar')
	os.mkdir_all(legacy_importer_dir) or { panic(err) }
	os.mkdir_all(legacy_neighbour) or { panic(err) }
	os.write_file(os.join_path(legacy_root, 'v.mod'), "Module { name: 'legacy' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path(legacy_neighbour, 'bar.v'), 'module bar\n') or { panic(err) }
	legacy_importer := os.join_path(legacy_importer_dir, 'foo.v')
	os.write_file(legacy_importer, 'module foo\n') or { panic(err) }

	// A project with no manifest at all, whose root is named `modules`: nothing
	// but the sources in it says where the project is.
	bare_root := os.join_path(root, 'bare', 'modules')
	bare_entry_dir := os.join_path(bare_root, 'src')
	bare_module := os.join_path(bare_root, 'foo')
	os.mkdir_all(bare_entry_dir) or { panic(err) }
	os.mkdir_all(bare_module) or { panic(err) }
	os.write_file(os.join_path(bare_module, 'foo.v'), 'module foo\n') or { panic(err) }
	bare_entry := os.join_path(bare_entry_dir, 'main.v')
	os.write_file(bare_entry, 'module main\n') or { panic(err) }

	// A manifestless project whose entry sources are nested outside `modules/`.
	// The entry root, rather than a shallow scan of its parent, identifies the
	// sibling `modules/` directory as the retired lookup level.
	nested_root := os.join_path(root, 'nested')
	nested_entry_dir := os.join_path(nested_root, 'src')
	nested_namespace := os.join_path(nested_root, 'modules')
	nested_importer_dir := os.join_path(nested_namespace, 'foo')
	nested_neighbour := os.join_path(nested_namespace, 'bar')
	os.mkdir_all(nested_entry_dir) or { panic(err) }
	os.mkdir_all(nested_importer_dir) or { panic(err) }
	os.mkdir_all(nested_neighbour) or { panic(err) }
	os.write_file(os.join_path(nested_entry_dir, 'main.v'), 'module main\n') or { panic(err) }
	nested_importer := os.join_path(nested_importer_dir, 'foo.v')
	os.write_file(nested_importer, 'module foo\n') or { panic(err) }
	os.write_file(os.join_path(nested_neighbour, 'bar.v'), 'module bar\n') or { panic(err) }

	prefs := new_preferences()
	assert prefs.get_module_path('foo', entry_file) == os.real_path(root_module)
	assert prefs.get_module_path('foo', bare_entry) == os.real_path(bare_module)
	assert prefs.get_module_path('bar', legacy_importer) != os.real_path(legacy_neighbour)
	// By the name the layout gives it, the neighbour resolves from the project.
	assert prefs.get_module_path('modules.bar', legacy_importer) == os.real_path(legacy_neighbour)
	mut nested_prefs := new_preferences()
	nested_prefs.module_resolution_root = nested_entry_dir
	assert nested_prefs.get_module_path('bar', nested_importer) != os.real_path(nested_neighbour)
	assert nested_prefs.get_module_path('modules.bar', nested_importer) == os.real_path(nested_neighbour)

	// The rule itself: the namespace is the one with a project around it.
	assert is_retired_modules_namespace(legacy_namespace, legacy_root)
	assert is_retired_modules_namespace(nested_namespace, nested_entry_dir)
	assert !is_retired_modules_namespace(project_root, entry_dir)
	assert !is_retired_modules_namespace(bare_root, bare_entry_dir)
	assert !is_retired_modules_namespace(legacy_root, legacy_root)
}

fn test_retired_modules_namespace_follows_filesystem_case_semantics() {
	root := os.join_path(os.vtmp_dir(), 'v_pref_modules_case_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	entry_dir := os.join_path(root, 'src')
	namespace := os.join_path(root, 'Modules')
	importer_dir := os.join_path(namespace, 'case_user_28575')
	neighbour := os.join_path(namespace, 'case_peer_28575')
	os.mkdir_all(entry_dir) or { panic(err) }
	os.mkdir_all(importer_dir) or { panic(err) }
	os.mkdir_all(neighbour) or { panic(err) }
	importer := os.join_path(importer_dir, 'user.v')
	os.write_file(importer, 'module case_user_28575\n') or { panic(err) }
	os.write_file(os.join_path(neighbour, 'peer.v'), 'module case_peer_28575\n') or { panic(err) }

	// On a case-sensitive filesystem `Modules` is an ordinary, distinct name.
	// Elsewhere the literal `modules` path reaches this same directory and the
	// retired-namespace rule must therefore apply to its actual spelling too.
	literal_namespace_resolves := os.is_dir(os.join_path(root, 'modules'))
	assert is_retired_modules_namespace(namespace, entry_dir) == literal_namespace_resolves
	if !literal_namespace_resolves {
		return
	}
	mut prefs := new_preferences()
	prefs.module_resolution_root = entry_dir
	assert prefs.get_module_path('case_peer_28575', importer) != os.real_path(neighbour)
	qualified := prefs.get_module_path('modules.case_peer_28575', importer)
	assert qualified.to_lower_ascii() == os.real_path(neighbour).to_lower_ascii()
}

fn workspace_sibling_fixture() (string, string, string) {
	root := os.join_path(os.real_path(os.temp_dir()), 'v_pref_workspace_${os.getpid()}')
	os.rmdir_all(root) or {}
	lib_dir := os.join_path(root, 'packages', 'ws-sibling-lib')
	app_dir := os.join_path(root, 'packages', 'ws-sibling-app')
	os.mkdir_all(os.join_path(lib_dir, 'sub')) or { panic(err) }
	os.mkdir_all(app_dir) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'),
		"Module { name: 'wsroot' workspaces: ['packages/*'] }\n") or { panic(err) }
	os.write_file(os.join_path(lib_dir, 'v.mod'), "Module { name: 'ws_sibling_lib' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path(lib_dir, 'ws_sibling_lib.v'), 'module ws_sibling_lib\n') or {
		panic(err)
	}
	os.write_file(os.join_path(lib_dir, 'sub', 'sub.v'), 'module sub\n') or { panic(err) }
	os.write_file(os.join_path(app_dir, 'v.mod'), "Module { name: 'ws_sibling_app' }\n") or {
		panic(err)
	}
	main_file := os.join_path(app_dir, 'main.v')
	os.write_file(main_file, 'module main\n') or { panic(err) }
	return root, lib_dir, main_file
}

fn test_workspace_sibling_module_path_matches_manifest_name() {
	root, lib_dir, main_file := workspace_sibling_fixture()
	defer {
		os.rmdir_all(root) or {}
	}
	// The directory does not mirror the import name; only the manifest matches.
	assert workspace_sibling_module_path('ws_sibling_lib', main_file) == os.real_path(lib_dir)
	assert workspace_sibling_module_path('ws_sibling_lib.sub', main_file) == os.real_path(os.join_path_single(lib_dir,
		'sub'))
	assert workspace_sibling_module_path('ws_sibling_unknown', main_file) == ''
	// Outside any workspace nothing resolves.
	plain := os.join_path(os.temp_dir(), 'v_pref_workspace_plain_${os.getpid()}')
	os.mkdir_all(plain) or { panic(err) }
	defer {
		os.rmdir_all(plain) or {}
	}
	plain_file := os.join_path(plain, 'main.v')
	os.write_file(plain_file, 'module main\n') or { panic(err) }
	assert workspace_sibling_module_path('ws_sibling_lib', plain_file) == ''
}

fn test_get_module_path_finds_workspace_siblings_by_name() {
	root, lib_dir, main_file := workspace_sibling_fixture()
	defer {
		os.rmdir_all(root) or {}
	}
	prefs := new_preferences()
	assert prefs.get_module_path('ws_sibling_lib', main_file) == os.real_path(lib_dir)
	assert prefs.get_module_path('ws_sibling_lib.sub', main_file) == os.real_path(os.join_path_single(lib_dir,
		'sub'))
	// A root file imports members by name too.
	root_file := os.join_path(root, 'main.v')
	os.write_file(root_file, 'module main\n') or { panic(err) }
	assert prefs.get_module_path('ws_sibling_lib', root_file) == os.real_path(lib_dir)
}

fn test_workspace_member_precedes_installed_copy_without_overriding_explicit_paths() {
	root, lib_dir, main_file := workspace_sibling_fixture()
	previous_modules := os.getenv_opt('VMODULES')
	defer {
		if value := previous_modules {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(root) or {}
	}
	installed_root := os.join_path(root, 'installed')
	installed_lib := os.join_path(installed_root, 'ws_sibling_lib')
	os.mkdir_all(os.join_path(installed_lib, 'sub'))!
	os.write_file(os.join_path(installed_lib, 'library.v'), 'module ws_sibling_lib\n')!
	os.write_file(os.join_path(installed_lib, 'sub', 'sub.v'), 'module sub\n')!
	os.setenv('VMODULES', installed_root, true)
	mut prefs := new_preferences()
	assert prefs.get_module_path('ws_sibling_lib', main_file) == os.real_path(lib_dir)
	assert prefs.get_module_path('ws_sibling_lib.sub', main_file) == os.real_path(os.join_path(lib_dir,
		'sub'))
	prefs.module_search_paths = [installed_root]
	assert prefs.get_module_path('ws_sibling_lib', main_file) == os.real_path(installed_lib)
	prefs.module_search_paths = []
	prefs.vroot = os.join_path(root, 'toolchain')
	stdlib := os.join_path(prefs.vroot, 'vlib', 'ws_sibling_lib')
	os.mkdir_all(stdlib)!
	os.write_file(os.join_path(stdlib, 'library.v'), 'module ws_sibling_lib\n')!
	assert prefs.get_module_path('ws_sibling_lib', main_file) == os.real_path(stdlib)
}

fn test_ccompiler_can_assemble_rejects_a_tcc_alias() {
	$if windows {
		return
	}
	test_root := os.join_path(os.vtmp_dir(), 'v_pref_assembler_${os.getpid()}')
	os.mkdir_all(test_root) or { panic(err) }
	old_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', old_path, true)
		os.rmdir_all(test_root) or {}
	}
	alias_path := os.join_path(test_root, 'cc')
	os.write_file(alias_path, '#!/bin/sh\nprintf "tcc version 0.9.27 (x86_64 Linux)\\n"\n') or {
		panic(err)
	}
	os.chmod(alias_path, 0o700) or { panic(err) }
	assert !ccompiler_can_assemble(alias_path)
	os.setenv('PATH', test_root, true)
	assert find_system_assembler() == none

	os.write_file(alias_path, '#!/bin/sh\nprintf "OpenBSD clang version 16.0.6\\n"\n') or {
		panic(err)
	}
	assert ccompiler_can_assemble(alias_path)
	found := find_system_assembler() or { panic('the fake Clang was not found') }
	assert found == alias_path
}

fn test_tcc_with_prod_requested_needs_both_prod_and_a_tinycc_name() {
	assert tcc_with_prod_requested(['-prod', '-cc', 'tcc', 'main.v'])
	assert tcc_with_prod_requested(['-cc', 'C:/tools/tcc.exe', '-prod', 'main.v'])
	assert tcc_with_prod_requested(['-cc=tinyc', '-prod', 'main.v'])
	assert tcc_with_prod_requested(['-prod', '-cc', 'TCC.EXE', 'main.v'])
	assert !tcc_with_prod_requested(['-cc', 'tcc', 'main.v'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'clang', 'main.v'])
	assert !tcc_with_prod_requested(['-prod', '-cc'])
	assert !tcc_with_prod_requested(['-prod', 'main.v'])
	// The last `-cc` wins, so a `VFLAGS=-cc tcc` can be overridden on the command line.
	assert !tcc_with_prod_requested(['-cc', 'tcc', '-prod', '-cc', 'gcc', 'main.v'])
	assert tcc_with_prod_requested(['-cc', 'gcc', '-prod', '-cc', 'tcc', 'main.v'])
}

fn test_tcc_prod_detection_does_not_match_unrelated_names_or_backends() {
	assert !tcc_with_prod_requested(['-prod', '-cc', 'distcc'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'notcc'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-b', 'arm64'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-native'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-b', 'native'])
	assert tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-native', '-b', 'c'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-b', 'c', '-native'])
	assert tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-cflags', '-native'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-b', 'fastc'])
	assert tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-b', 'arm64', '-b', 'c'])
	assert !tcc_with_prod_requested(['-cc', '-prod'])
}

fn test_tcc_prod_detection_checks_compiler_aliases() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_pref_prod_alias_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	alias := os.join_path(root, 'cc')
	os.write_file(alias, '#!/bin/sh\nprintf "tcc version 0.9.27\\n"\n')!
	os.chmod(alias, 0o700)!
	assert tcc_with_prod_requested(['-prod', '-cc', alias])
	os.write_file(alias, '#!/bin/sh\nprintf "clang version 18.0.0\\n"\n')!
	assert !tcc_with_prod_requested(['-prod', '-cc', alias])
	os.write_file(alias, '#!/bin/sh\nprintf "clang version 19.1.7\\nInstalledDir: /opt/tinycc-tcc version-compatible-sdk/bin\\n"\n')!
	assert !ccompiler_is_tinycc(alias)
	assert !tcc_with_prod_requested(['-prod', '-cc', alias])
	assert ccompiler_can_assemble(alias)
}

fn test_ccompiler_version_is_tinycc_recognizes_banner_lines_only() {
	for banner in ['tcc version 0.9.27 (arm64 Darwin)', 'TinyCC version 0.9.27',
		'Tiny C Compiler 0.9.27', 'Tiny C Compiler - Copyright (C) 2001-2026',
		'warning: wrapper\n  tcc version 0.9.27\n', 'TinyCC'] {
		assert ccompiler_version_is_tinycc(banner), banner
	}
	for version in ['clang version 19.1.7\nInstalledDir: /opt/tinycc-compatible-sdk/bin',
		'clang version 19.1.7\nInstalledDir: /opt/tcc version-compatible-sdk/bin',
		'gcc version 14.0\nConfigured with: --prefix=/opt/tiny c compiler-sdk',
		'clang version 19.1.7 (supports TinyCC-compatible inputs)', 'notcc version 1.0'] {
		assert !ccompiler_version_is_tinycc(version), version
	}
}

fn test_ccompiler_version_is_gcc_or_clang_recognizes_banner_lines_only() {
	for banner in ['clang version 19.1.7', 'Apple clang version 21.0.0 (clang-2100.4.1.1)',
		'Ubuntu clang version 14.0.0-1ubuntu1.1\nTarget: x86_64-pc-linux-gnu',
		'cc (Ubuntu 11.4.0) 11.4.0\nCopyright (C) 2021 Free Software Foundation, Inc.\nThis is free'] {
		assert ccompiler_version_is_gcc_or_clang(banner), banner
	}
	for version in ['tcc version 0.9.27 (arm64 Darwin)', 'TinyCC 0.9.27\nInstalledDir: /opt/clang/bin',
		'InstalledDir: /opt/clang version 19/bin', "tcc: error: invalid option -- '--version'",
		'distributed under the license of the Free Software Foundation, Inc.', ''] {
		assert !ccompiler_version_is_gcc_or_clang(version), version
	}
}

fn test_ccompiler_is_tinycc_starts_a_compiler_only_for_what_is_not_known() {
	$if windows {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v_pref_known_versions_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compiler := os.join_path(root, 'cc')
	calls := os.join_path(root, 'calls')
	for version, flags in {
		'clang version 18.0.0':    ['--version']
		'tcc version 0.9.27':      ['--version']
		'an unknown compiler 1.0': ['--version', '-v']
	} {
		os.write_file(compiler, '#!/bin/sh\necho "$1" >> "${calls}"\necho "${version}"\n')!
		os.chmod(compiler, 0o700)!
		os.write_file(calls, '')!
		is_tinycc := version.starts_with('tcc')
		assert ccompiler_is_tinycc(compiler) == is_tinycc, version
		assert os.read_lines(calls)! == flags, version
		os.write_file(calls, '')!
		known := {
			compiler: os.Result{
				output: version
			}
		}
		assert ccompiler_is_tinycc_knowing(compiler, known) == is_tinycc, version
		assert os.read_lines(calls)! == flags[1..], version
	}
}

fn test_tinycc_file_name_matches_tcc_names_only() {
	for name in ['tcc', 'tcc.exe', 'TCC.EXE', 'tinyc', 'tinycc', 'x86_64-w64-mingw32-tcc'] {
		assert tinycc_file_name(name), name
	}
	for name in ['distcc', 'notcc', 'notcc.exe', 'gcc', 'clang', 'cc'] {
		assert !tinycc_file_name(name), name
	}
}

fn test_tcc_with_prod_requested_finds_tinycc_under_another_name() {
	bundled := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(bundled) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_pref_tinycc_alias_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	alias_path := os.join_path(root, 'cc_alias.exe')
	os.cp(bundled, alias_path) or { panic(err) }
	// Shared TinyCC builds need their adjacent DLL even to print the version.
	libtcc := os.join_path(os.dir(bundled), 'libtcc.dll')
	if os.is_file(libtcc) {
		os.cp(libtcc, os.join_path(root, 'libtcc.dll')) or { panic(err) }
	}
	assert tcc_with_prod_requested(['-prod', '-cc', alias_path])
	assert !tcc_with_prod_requested(['-cc', alias_path])
}

fn test_tcc_with_prod_requested_ignores_other_executables_with_tcc_in_their_name() {
	root := os.join_path(os.vtmp_dir(), 'v_pref_notcc_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	// The V executable is a real compiler driver that is not TinyCC.
	not_tinycc := os.join_path(root, 'notcc.exe')
	os.cp(@VEXE, not_tinycc) or { panic(err) }
	assert !tcc_with_prod_requested(['-prod', '-cc', not_tinycc])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'distcc'])
}

fn test_tcc_prod_detection_skips_option_values() {
	assert !tcc_with_prod_requested(['-cc', 'tcc', '-o', '-prod', 'main.v'])
	assert !tcc_with_prod_requested(['-prod', '-cc', 'clang', '-o', '-cc=tcc', 'main.v'])
	assert tcc_with_prod_requested(['-prod', '-cc', 'tcc', '-o', '-b=arm64', 'main.v'])
	assert tcc_with_prod_requested(['-profile', '-prod', '-cc', 'tcc', 'main.v'])
	assert tcc_with_prod_requested(['-profile', 'report.txt', '-prod', '-cc', 'tcc', 'main.v'])
}

fn test_tcc_prod_detection_uses_recorded_wrapper_directory_without_chdir() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_pref_cwd_${os.getpid()}')
	project := os.join_path(root, 'tinycc-project')
	os.mkdir_all(project)!
	defer { os.rmdir_all(root) or {} }
	wrapper := os.join_path(root, 'wrapper')
	os.write_file(wrapper, '#!/bin/sh\ncase "$PWD" in\n*/tinycc-project) echo "tcc version 0.9.27" ;;\n*) echo "clang version 19.1.7" ;;\nesac\n')!
	os.chmod(wrapper, 0o700)!
	before := os.getwd()
	for args in [['-prod', '-cc', wrapper], ['-prod', '-cc', '../wrapper'],
		['-prod', '-cc=../wrapper']] {
		assert tcc_with_prod_requested_in(args, project)
	}
	assert !tcc_with_prod_requested_in(['-prod', '-cc', wrapper], root)
	assert !tcc_with_prod_requested_in(['-cc', wrapper], project)
	assert !tcc_with_prod_requested_in(['-cc', wrapper, '-o', '-prod'], project)
	assert os.getwd() == before
	bare := 'pref_context_cc_${os.getpid()}'
	os.cp(wrapper, os.join_path(project, bare))!
	os.chmod(os.join_path(project, bare), 0o700)!
	saved_path := os.getenv('PATH')
	defer { os.setenv('PATH', saved_path, true) }
	for prefix in ['.', ''] {
		os.setenv('PATH', prefix + os.path_delimiter + saved_path, true)
		assert tcc_with_prod_requested_in(['-prod', '-cc', bare], project)
		assert !tcc_with_prod_requested_in(['-prod', '-cc', bare], root)
		assert os.getenv('PATH') == prefix + os.path_delimiter + saved_path
	}
	os.mkdir_all(os.join_path(project, 'bin'))!
	os.mv(os.join_path(project, bare), os.join_path(project, 'bin', bare))!
	os.setenv('PATH', 'bin' + os.path_delimiter + saved_path, true)
	assert tcc_with_prod_requested_in(['-prod', '-cc', bare], project)
	assert os.getwd() == before
}

fn test_tcc_prod_detection_prefers_launchable_local_compiler_before_path() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_pref_local_cc_${os.getpid()}')
	project := os.join_path(root, 'project')
	bin := os.join_path(root, 'bin')
	os.mkdir_all(project)!
	os.mkdir_all(bin)!
	saved_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', saved_path, true)
		os.rmdir_all(root) or {}
	}
	local := os.join_path(project, 'clang')
	search := os.join_path(bin, 'clang')
	os.write_file(local, '#!/bin/sh\necho "tcc version 0.9.27"\n')!
	os.write_file(search, '#!/bin/sh\necho "clang version 19.1.7"\n')!
	os.chmod(local, 0o700)!
	os.chmod(search, 0o700)!
	os.setenv('PATH', bin + os.path_delimiter + saved_path, true)
	before := os.getwd()
	assert ccompiler_path_in('clang', project) == local
	assert tcc_with_prod_requested_in(['-prod', '-cc', 'clang'], project)
	assert !tcc_with_prod_requested_in(['-prod', '-cc', 'clang'], root)
	os.write_file(local, '#!/bin/sh\necho "clang version 19.1.7"\n')!
	os.write_file(search, '#!/bin/sh\necho "tcc version 0.9.27"\n')!
	assert !tcc_with_prod_requested_in(['-prod', '-cc', 'clang'], project)
	assert tcc_with_prod_requested_in(['-prod', '-cc', 'clang'], root)
	assert os.getwd() == before
}

fn test_ccompiler_windows_explicit_path_uses_exe_not_com_or_cmd() {
	root := os.join_path(os.vtmp_dir(), 'v_pref_windows_paths_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'clang')
	for suffix in ['', '.com', '.exe', '.cmd', '.bin'] {
		os.write_file(path + suffix, 'dummy executable-path fixture')!
		os.chmod(path + suffix, if suffix in ['.com', '.exe', '.cmd'] { 0o700 } else { 0o600 })!
	}
	assert ccompiler_windows_executable_path(path) == path + '.exe'
	assert ccompiler_windows_executable_path(path + '.bin') == path + '.bin'
	os.rm(path + '.exe')!
	assert ccompiler_windows_executable_path(path) == path
	os.rm(path)!
	assert ccompiler_windows_executable_path(path) == path
	$if windows {
		assert os.real_path(ccompiler_path_in('./clang.bin', root)) == os.real_path(path + '.bin')
	}
}

fn test_ccompiler_windows_percent_expansion_matches_launch_spelling() {
	name := 'V_PREF_COMPILER_SDK_${os.getpid()}'
	missing := 'V_PREF_COMPILER_UNSET_${os.getpid()}'
	previous := os.getenv(name)
	defer {
		if previous == '' { os.unsetenv(name) } else { os.setenv(name, previous, true) }
	}
	os.setenv(name, 'C:/compiler sdk', true)
	assert ccompiler_windows_expand_env_vars('%${name}%/clang.exe') == 'C:/compiler sdk/clang.exe'
	assert ccompiler_windows_expand_env_vars('%${missing}%/clang.exe') == '%${missing}%/clang.exe'
	assert ccompiler_windows_expand_env_vars('%%/clang.exe') == '%%/clang.exe'
	assert ccompiler_windows_expand_env_vars('%${name}/clang.exe') == '%${name}/clang.exe'
}

// Each alias below is one that the `-os`/`-arch` options and the `_<os>.v`/`.v`
// file suffixes accept, so a missing alias silently drops a whole platform from
// source selection.
fn test_normalized_os_maps_aliases_to_canonical_names() {
	for alias, canonical in {
		'darwin':     'macos'
		'mac':        'macos'
		'macos':      'macos'
		'win32':      'windows'
		'windows':    'windows'
		'linux':      'linux'
		'emscripten': 'wasm32_emscripten'
	} {
		assert normalized_os(alias) == canonical
	}
}

fn test_normalized_arch_maps_aliases_to_canonical_names() {
	for alias, canonical in {
		'x64':         'amd64'
		'x86_64':      'amd64'
		'amd64':       'amd64'
		'aarch64':     'arm64'
		'i386':        'x86'
		'x32':         'x86'
		'ia-32':       'x86'
		'aarch32':     'arm32'
		'rv32':        'riscv32'
		'risc-v32':    'riscv32'
		'rv64':        'riscv64'
		'riscv':       'riscv64'
		'ppc32':       'ppc'
		'powerpc':     'ppc'
		'wasm':        'wasm32'
		'loongarch64': 'loongarch64'
	} {
		assert normalized_arch(alias) == canonical
	}
}

fn test_arch_from_string_canonicalizes_known_aliases_only() {
	assert arch_from_string('x86_64') or { '' } == 'amd64'
	assert arch_from_string('aarch64') or { '' } == 'arm64'
	assert arch_from_string('rv32') or { '' } == 'riscv32'
	assert arch_from_string('wasm') or { '' } == 'wasm32'
	// Trimming and lowercasing happen before the lookup.
	assert arch_from_string(' X86_64 ') or { '' } == 'amd64'
	// `c` and `js` name a backend, not an architecture.
	assert arch_from_string('c') == none
	assert arch_from_string('js') == none
	assert arch_from_string('native') == none
	assert arch_from_string('wasm32_emscripten') == none
	assert arch_from_string('') == none
}

// A backend name must never be read as an architecture: `wasm` spells both, and
// treating it as an arch would hide `*.wasm.v` from `-b wasm` while making every
// native host skip it as foreign.
fn test_suffix_is_backend_name_accepts_backends_and_rejects_architectures() {
	for backend in known_backend_suffixes {
		assert suffix_is_backend_name(backend)
	}
	assert suffix_is_backend_name('C')
	assert suffix_is_backend_name(' JS ')
	assert !suffix_is_backend_name('arm64')
	assert !suffix_is_backend_name('amd64')
	assert !suffix_is_backend_name('wasm32')
	assert !suffix_is_backend_name('')
}

fn test_option_may_consume_value_lists_the_value_taking_options() {
	for option in ['-wasm-stack-top', '-arch', '-e', '-subsystem', '-icon', '--icon', '-seticon',
		'--seticon', '-gc', '-print_autofree_vars_in_fn', '-trace-fns', '-prof', '-profile', '-cov',
		'-coverage', '-profile-fns', '-run-only', '-exclude', '-file-list', '-test-runner',
		'-dump-c-flags', '-dump-modules', '-dump-files', '-dump-defines', '-generate-c-project',
		'-macosx-version-min', '-os', '-printfn', '-cflags', '-ldflags', '-d', '-define',
		'-message-limit', '-meta-limit', '-thread-stack-size', '-cc', '-c++', '-std', '-c-extensions',
		'-cxx-std', '-checker-match-exhaustive-cutoff-limit', '-o', '-output', '-b', '-backend',
		'-compile-backend', '--compile-backend', '-path', '-bare-builtin-dir', '-target', '-platform',
		'-custom-prelude', '-raw-vsh-tmp-prefix', '-cmain', '-line-info', '-memory-limit',
		'--memory-limit', '-wit'] {
		assert option_may_consume_value(option), '`${option}` should consume a value'
	}
	for option in ['-prod', '-g', '-cg', '-silent', '-h', '-version', '', 'not-an-option', '-ccflags',
		'-component'] {
		assert !option_may_consume_value(option), '`${option}` should not consume a value'
	}
}

fn test_supported_test_runners_list_quotes_every_runner() {
	assert supported_test_runners_list() == '`normal`, `simple`, `tap`, `dump`, `teamcity`'
	assert supported_test_runners_list() == supported_test_runners.map('`${it}`').join(', ')
}

// `nix` names a family, `all` means every target, and a specific os name must not
// be satisfied by a different one.
fn test_os_is_target_of_matches_the_named_target_or_its_family() {
	assert os_is_target_of('linux', 'nix')
	assert os_is_target_of('macos', 'nix')
	assert !os_is_target_of('windows', 'nix')
	assert !os_is_target_of('linux', 'windows')
	assert !os_is_target_of('windows', 'linux')
	assert !os_is_target_of('linux', 'darwin')
	assert !os_is_target_of('macos', 'linux')
	assert os_is_target_of('macos', 'darwin')
	// `all` is the one target every os answers yes to.
	assert os_is_target_of('all', 'windows')
	assert os_is_target_of('all', 'vinix')
	// Only the BSDs satisfy `bsd`; macOS is one of them.
	assert os_is_target_of('freebsd', 'bsd')
	assert os_is_target_of('macos', 'bsd')
	assert !os_is_target_of('linux', 'bsd')
	// The host os is aliased before the comparison.
	assert !os_is_target_of('darwin', 'linux')
	assert !os_is_target_of('win32', 'nix')
	assert !os_is_target_of('mac', 'linux')
}

// A release that does not start with a decimal major version is not rejected:
// the comparison is a version test, not a malformed-input error.
fn test_darwin_release_rejects_tcc_executables_reads_the_major_version() {
	assert !darwin_release_rejects_tcc_executables('26.1.0')
	assert !darwin_release_rejects_tcc_executables('26')
	assert darwin_release_rejects_tcc_executables('27.0.1')
	assert darwin_release_rejects_tcc_executables('27')
	assert darwin_release_rejects_tcc_executables('28.3')
	assert !darwin_release_rejects_tcc_executables('')
	assert !darwin_release_rejects_tcc_executables('abc')
	assert !darwin_release_rejects_tcc_executables('.')
	assert !darwin_release_rejects_tcc_executables('x27')
}

fn test_host_os_name_reports_the_machine_running_the_compiler() {
	os.setenv('TERMUX_VERSION', '', true)
	defer {
		os.unsetenv('TERMUX_VERSION')
	}
	assert host_os_name() == host_target().os
	assert host_os_name() in ['windows', 'macos', 'linux', 'freebsd', 'openbsd', 'netbsd', 'dragonfly',
		'android', 'termux', 'ios', 'solaris', 'qnx', 'haiku', 'serenity', 'vinix', 'wasm32_emscripten']
	// Termux runs natively on the device, so it is reported apart from Android.
	os.setenv('TERMUX_VERSION', '1', true)
	assert host_os_name() == 'termux'
}

const macos_v_vexe_present_env = 'V_MACOS_V3_CALLER_VEXE_PRESENT'
const macos_v_vchild_present_env = 'V_MACOS_V3_CALLER_VCHILD_PRESENT'

// The V driver reads the same two variables when it evaluates the
// `// vtest build:` constraints of a file, so a mismatch between what a test
// runner writes here and what the driver reads there silently drops a file.
fn test_build_facts_and_defines_round_trip_through_the_environment() {
	previous_facts := os.getenv_opt('VBUILD_FACTS')
	previous_defines := os.getenv_opt('VBUILD_DEFINES')
	defer {
		if value := previous_facts {
			os.setenv('VBUILD_FACTS', value, true)
		} else {
			os.unsetenv('VBUILD_FACTS')
		}
		if value := previous_defines {
			os.setenv('VBUILD_DEFINES', value, true)
		} else {
			os.unsetenv('VBUILD_DEFINES')
		}
	}
	set_build_flags_and_defines(['linux', 'gcc'], ['prod', 'trace_parser'])
	facts, defines := get_build_facts_and_defines()
	assert facts == ['linux', 'gcc']
	assert defines == ['prod', 'trace_parser']
	set_build_flags_and_defines([], [])
	empty_facts, empty_defines := get_build_facts_and_defines()
	assert empty_facts == []
	assert empty_defines == []
	// An environment variable that was never set reads back as no facts either.
	os.unsetenv('VBUILD_FACTS')
	os.unsetenv('VBUILD_DEFINES')
	missing_facts, missing_defines := get_build_facts_and_defines()
	assert missing_facts == []
	assert missing_defines == []
}

// The private environment the macOS driver adds must not be mistaken for a
// caller-visible one, so `$env()` at compile time sees whatever it expects.
fn test_has_macos_v_caller_environment_requires_both_markers() {
	vexe_present := macos_v_vexe_present_env
	vchild_present := macos_v_vchild_present_env
	previous_vexe := os.getenv_opt(vexe_present)
	previous_vchild := os.getenv_opt(vchild_present)
	defer {
		if value := previous_vexe {
			os.setenv(vexe_present, value, true)
		} else {
			os.unsetenv(vexe_present)
		}
		if value := previous_vchild {
			os.setenv(vchild_present, value, true)
		} else {
			os.unsetenv(vchild_present)
		}
	}
	os.setenv(vexe_present, '1', true)
	assert !has_macos_v_caller_environment()
	os.setenv(vchild_present, '0', true)
	assert has_macos_v_caller_environment()
	// Anything other than `0` or `1` is not a marker at all.
	os.setenv(vchild_present, 'yes', true)
	assert !has_macos_v_caller_environment()
	os.unsetenv(vchild_present)
	assert !has_macos_v_caller_environment()
	os.setenv(vexe_present, '', true)
	os.setenv(vchild_present, '0', true)
	assert !has_macos_v_caller_environment()
}

// The host target is what the compiler is running on, so it has to agree with the
// os and arch reported for it, and it must be a target the tables accept.
fn test_host_target_is_self_consistent() {
	target := host_target()
	assert target.os == normalized_os(target.os)
	assert target.arch == normalized_arch(target.arch)
	assert target.os == host_os_name()
	assert target.arch == host_arch()
	assert target_from(target.os, target.arch) or { panic(err) } == target
	assert target.abi in ['windows', 'darwin', 'android', 'emscripten', 'gnu']
	assert target.endian in ['little', 'big']
	assert target.pointer_bits in [32, 64]
	assert target.object_format in ['coff', 'macho', 'wasm', 'elf']
	// The default thread stack size is derived only from the pointer width.
	assert target.default_thread_stack_size() == if target.pointer_bits == 32 {
		2 * 1024 * 1024
	} else {
		8 * 1024 * 1024
	}
}

fn test_own_name_import_in_source_reads_what_binds_the_name_of_the_module() {
	for source, expected in {
		'module zone\nimport lib.zone\n':                                        'lib.zone'
		'module zone\r\n\r\nimport os\r\nimport lib.zone\r\n':                   'lib.zone'
		'module zone\nimport lib.zone { State }\n':                              'lib.zone'
		'module zone\nimport lib.zone // the outer one\n':                       'lib.zone'
		'module zone\nimport lib.zone as zone\n':                                'lib.zone'
		'module zone\nimport lib.other as zone\n':                               'lib.other'
		'module zone\n\$if linux {\n\timport lib.zone\n}\n':                     'lib.zone'
		'@[has_globals]\nmodule zone\n#flag -lm\n/*\nfn x\n*/\nimport a.zone\n': 'a.zone'
		'module zone\nimport lib.zone as other\n':                               ''
		'module zone\nimport lib.zones\nimport lib.ozone\nimport zone.lib\n':    ''
		'module zone\nimport zone\n':                                            ''
		'module zone\n/*\nimport lib.zone\n*/\n// import lib.zone\n':            ''
		"module zone\npub const text = '\nimport lib.zone\n'\n":                 ''
		'module main\nimport lib.main\n':                                        ''
		'import lib.zone\n':                                                     ''
		'':                                                                      ''
	} {
		assert own_name_import_in_source(source, declared_module_in_source(source)) == expected, source
	}
}

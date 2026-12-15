module driver

import os
import v.pref
import v.tempname
import v.flat

fn test_manifest_subdir_test_without_local_source_includes_whole_module() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_test_only_subdir_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'src', 'tests'))!
	os.mkdir_all(os.join_path(root, 'src', 'parts'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sample', base_url: 'src', subdirs: ['tests', 'parts'] }\n")!
	root_file := os.join_path(root, 'src', 'sample.v')
	part_file := os.join_path(root, 'src', 'parts', 'part.v')
	test_file := os.join_path(root, 'src', 'tests', 'sample_test.v')
	os.write_file(root_file, 'module sample\nfn root_value() int { return 40 }\n')!
	os.write_file(part_file, 'module sample\nfn part_value() int { return 2 }\n')!
	os.write_file(test_file, 'module sample\nfn test_value() {}\n')!
	os.write_file(os.join_path(root, 'src', 'parts', 'unselected_test.v'), 'module sample\nfn test_unselected() {}\n')!
	prefs := pref.new_preferences()
	mut a := flat.FlatAst.new()
	files := same_dir_module_source_files(mut a, test_file, 'sample', prefs)
	assert files.len == 2
	assert os.real_path(root_file) in files
	assert os.real_path(part_file) in files
	assert test_file !in files
}

fn test_shadow_explicit_roots_preserves_filesystem_root() {
	root := os.real_path(os.path_separator)
	prefs := pref.Preferences{
		module_search_paths: [root]
	}
	assert shadow_explicit_roots_for(&prefs, []) == [root]
}

fn test_project_sibling_modules_keep_local_priority_and_project_boundaries() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v3_project_siblings_${os.getpid()}')
	project := os.join_path(root, 'project')
	api := os.join_path(project, 'src', 'api')
	local := os.join_path(project, 'src', 'config')
	toolchain := os.join_path(root, 'toolchain')
	stdlib := os.join_path(toolchain, 'vlib', 'config')
	for dir in [api, local, stdlib] {
		os.mkdir_all(dir)!
	}
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, pref.module_search_stop_marker), '')!
	importer := os.join_path(api, 'api.v')
	os.write_file(importer, 'module api\n')!
	os.write_file(os.join_path(local, 'config.v'), 'module config\n')!
	os.write_file(os.join_path(stdlib, 'config.v'), 'module config\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = toolchain
	mut cache := map[string]V3ImportResolution{}
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, api,
		mut cache) == local

	// The same sibling wins when a manifest anchors a larger project.
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }\n")!
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, project,
		mut cache) == local

	// A manifest or boundary on the entry module must not promote a separate
	// project outside it ahead of the standard library.
	for marker in ['v.mod', '.git', '.hg', '.svn', pref.module_search_stop_marker] {
		path := os.join_path(api, marker)
		os.write_file(path, if marker == 'v.mod' { "Module { name: 'api' }\n" } else { '' })!
		cache.clear()
		assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, api,
			mut cache) == stdlib, marker
		os.rm(path)!
	}

	// Importers outside the entry project's root retain global precedence.
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer,
		os.join_path(root, 'other_project'), mut cache) == stdlib

	// An explicit path still determines nonlocal imports.
	prefs.module_search_paths = [os.join_path(toolchain, 'vlib')]
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, project,
		mut cache) == local
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer,
		os.join_path(root, 'other_project'), mut cache) == stdlib

	// A directory containing only sources for another target is not a candidate.
	os.rm(os.join_path(local, 'config.v'))!
	os.write_file(os.join_path(local, 'config_windows.c.v'), 'module config\n')!
	prefs.target = pref.target_from('linux', 'amd64')!
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'config', importer, project,
		mut cache) == stdlib
}

fn test_manifest_subdir_probe_stops_at_nested_modules() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_probe_nested_${os.getpid()}')
	os.rmdir_all(root) or {}
	first_search_root := os.join_path(root, 'first')
	second_search_root := os.join_path(root, 'second')
	outer := os.join_path(first_search_root, 'sample')
	valid := os.join_path(second_search_root, 'sample')
	os.mkdir_all(os.join_path(outer, 'parts', 'nested')) or { panic(err) }
	os.mkdir_all(valid) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(outer, 'v.mod'), "Module { name: 'outer', subdirs: ['parts'] }\n")!
	os.write_file(os.join_path(outer, 'parts', 'nested', 'v.mod'), "Module { name: 'nested' }\n")!
	os.write_file(os.join_path(outer, 'parts', 'nested', 'nested.v'), 'module nested\n\npub fn value() int { return 1 }\n')!
	os.write_file(os.join_path(valid, 'sample.v'), 'module sample\n\npub fn value() int { return 2 }\n')!

	prefs := pref.Preferences{
		module_search_paths: [first_search_root, second_search_root]
	}
	assert !module_path_has_v_sources(outer, &prefs)
	assert resolve_global_module_path(&prefs, 'sample', 'sample') == valid
	os.write_file(os.join_path(outer, 'parts', 'outer.v'), 'module outer\n\npub fn value() int { return 2 }\n')!
	assert module_path_has_v_sources(outer, &prefs)
}

fn test_manifest_subdir_probe_uses_configured_source_root() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_probe_base_url_${os.getpid()}')
	os.rmdir_all(root) or {}
	module_root := os.join_path(root, 'sample')
	source_subdir := os.join_path(module_root, 'src', 'core')
	os.mkdir_all(source_subdir) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(module_root, 'v.mod'), "Module { name: 'sample', base_url: 'src', subdirs: ['core'] }\n")!
	os.write_file(os.join_path(source_subdir, 'core.v'), 'module sample\n\npub fn value() int { return 1 }\n')!

	prefs := pref.Preferences{
		module_search_paths: [root]
	}
	assert module_path_has_v_sources(module_root, &prefs)
	assert resolve_global_module_path(&prefs, 'sample', 'sample') == module_root
}

fn test_manifest_subdir_probe_filters_sources_for_target() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_probe_target_${os.getpid()}')
	os.rmdir_all(root) or {}
	first_search_root := os.join_path(root, 'first')
	second_search_root := os.join_path(root, 'second')
	incompatible := os.join_path(first_search_root, 'sample')
	parts := os.join_path(incompatible, 'parts')
	valid := os.join_path(second_search_root, 'sample')
	os.mkdir_all(parts) or { panic(err) }
	os.mkdir_all(valid) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(incompatible, 'v.mod'), "Module { name: 'sample', subdirs: ['parts'] }\n")!
	os.write_file(os.join_path(parts, 'sample_windows.c.v'), 'module sample\n')!
	os.write_file(os.join_path(parts, 'sample_d_missing.v'), 'module sample\n')!
	os.write_file(os.join_path(parts, 'sample_test.v'), 'module sample\n')!
	os.write_file(os.join_path(parts, 'sample.js.v'), 'module sample\n')!
	os.write_file(os.join_path(valid, 'sample.v'), 'module sample\n')!
	linux := pref.target_from('linux', 'amd64') or { panic(err) }
	prefs := pref.Preferences{
		target:              linux
		module_search_paths: [first_search_root, second_search_root]
	}

	assert !module_path_has_v_sources(incompatible, &prefs)
	assert resolve_global_module_path(&prefs, 'sample', 'sample') == valid
}

fn test_cached_module_resolution_prefers_declared_workspace_members() {
	root := os.join_path(os.vtmp_dir(), 'v3_workspace_precedence_${os.getpid()}')
	os.rmdir_all(root) or {}
	previous_modules := os.getenv_opt('VMODULES')
	defer {
		if value := previous_modules {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(root) or {}
	}
	workspace := os.join_path(root, 'workspace')
	library := os.join_path(workspace, 'packages', 'local-library')
	application := os.join_path(workspace, 'packages', 'application')
	installed_root := os.join_path(root, 'installed')
	installed := os.join_path(installed_root, 'workspace_library')
	outside := os.join_path(root, 'outside')
	for dir in [library, application, installed, outside] {
		os.mkdir_all(dir)!
	}
	os.mkdir_all(os.join_path(library, 'sub'))!
	os.mkdir_all(os.join_path(installed, 'sub'))!
	os.write_file(os.join_path(workspace, 'v.mod'),
		"Module { name: 'workspace_root' workspaces: ['packages/*'] }\n")!
	os.write_file(os.join_path(library, 'v.mod'), "Module { name: 'workspace_library' }\n")!
	os.write_file(os.join_path(application, 'v.mod'), "Module { name: 'workspace_app' }\n")!
	for dir in [library, installed] {
		os.write_file(os.join_path(dir, 'library.v'), 'module workspace_library\n')!
		os.write_file(os.join_path(dir, 'sub', 'sub.v'), 'module sub\n')!
	}
	for dir in [workspace, application, outside] {
		os.write_file(os.join_path(dir, 'main.v'), 'module main\n')!
	}
	os.setenv('VMODULES', installed_root, true)
	mut prefs := pref.new_preferences()
	mut cache := map[string]V3ImportResolution{}
	outside_file := os.join_path(outside, 'main.v')
	app_file := os.join_path(application, 'main.v')
	root_file := os.join_path(workspace, 'main.v')
	// Populate the installed-module cache first: it must not decide what the
	// same import means inside an explicitly declared workspace.
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', outside_file,
		outside, mut cache) == installed
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', app_file,
		application, mut cache) == os.real_path(library)
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', root_file,
		workspace, mut cache) == os.real_path(library)
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library.sub', app_file,
		application, mut cache) == os.real_path(os.join_path(library, 'sub'))
	// Explicit search roots and the standard library retain priority.
	prefs.module_search_paths = [installed_root]
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', app_file,
		application, mut cache) == installed
	prefs.module_search_paths = []
	prefs.vroot = os.join_path(root, 'toolchain')
	stdlib := os.join_path(prefs.vroot, 'vlib', 'workspace_library')
	os.mkdir_all(stdlib)!
	os.write_file(os.join_path(stdlib, 'library.v'), 'module workspace_library\n')!
	cache.clear()
	assert resolve_project_or_pref_module_path_cached(prefs, 'workspace_library', app_file,
		application, mut cache) == stdlib
}

fn test_project_module_lookup_stays_inside_the_project() {
	root := os.join_path(os.vtmp_dir(), 'v3_project_import_scope_${tempname.unique_token()}')
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'project')
	local := os.join_path(project, 'math')
	sub := os.join_path(project, 'sub')
	dependency := os.join_path(root, 'project-installed', 'dep')
	alias_dir := os.join_path(project, 'project_math_alias')
	vroot := os.join_path(root, 'toolchain')
	stdlib := os.join_path(vroot, 'vlib', 'math')
	vlib_importer := os.join_path(vroot, 'vlib', 'example')
	for dir in [local, sub, dependency, alias_dir, stdlib, vlib_importer] {
		os.mkdir_all(dir)!
	}
	local_file := os.join_path(sub, 'app.v')
	dep_file := os.join_path(dependency, 'dep.v')
	vlib_file := os.join_path(vlib_importer, 'example.v')
	os.write_file(local_file, 'module main\n')!
	os.write_file(dep_file, 'module dep\n')!
	os.write_file(vlib_file, 'module example\n')!
	os.write_file(os.join_path(stdlib, 'math.v'), 'module math\n')!
	os.write_file(os.join_path(local, 'math.v'), 'module math\n')!
	os.write_file(os.join_path(alias_dir, 'alias.v'), "@[alias: '../math'] module project_math_alias\n")!

	prefs := pref.Preferences{ vroot: vroot }
	mut cache := map[string]V3ImportResolution{}
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', dep_file, project, mut cache) == stdlib
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', vlib_file, project, mut cache) == stdlib
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', local_file, project, mut cache) == local
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', '', project, mut cache) == local
	outside_via_project := '${project}${os.path_separator}..${os.path_separator}project-installed${os.path_separator}dep${os.path_separator}dep.v'
	assert resolve_project_or_pref_module_path_cached(prefs, 'math', outside_via_project,
		project, mut cache) == stdlib
	assert import_uses_explicit_module_alias(prefs, 'project_math_alias', local_file, project)
	assert import_uses_explicit_module_alias(prefs, 'project_math_alias', '', project)
	assert !import_uses_explicit_module_alias(prefs, 'project_math_alias', dep_file, project)
	assert resolve_local_or_project_module_path(prefs, 'project_math_alias', 'project_math_alias',
		local_file, project) == os.real_path(local)
	assert resolve_local_or_project_module_path(prefs, 'project_math_alias', 'project_math_alias',
		dep_file, project) == ''
}

fn test_declared_module_is_read_from_the_head_of_a_file() {
	root := os.join_path(os.vtmp_dir(), 'v3_declared_module_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'source.v')
	body := 'fn main() {\n\tprintln(1)\n}\n'.repeat(200)
	for source, expected in {
		'module alpha\n':                                       'alpha'
		'module alpha':                                         'alpha'
		'\n\n  module beta // the module\n':                    'beta'
		'// a comment\r\n/* one */ module gamma /* two */\r\n': 'gamma'
		'/*\nmodule hidden\n*/\nmodule delta\n':                'delta'
		'@[has_globals]\nmodule epsilon\n':                     'epsilon'
		'@[has_globals;\n  translated]\nmodule zeta\n':         'zeta'
		'// old style line ends\rmodule eta\rfn f() {}\r':      'eta'
		'// only a comment\n':                                  ''
		'fn first() {}\nmodule late\n':                         ''
		'import os\nmodule late\n':                             ''
		'':                                                     ''
	} {
		os.write_file(path, source)!
		assert declared_module_in_file(path) == expected, source
		if source.len == 0 || source[source.len - 1] in [`\n`, `\r`] {
			// The rest of a file changes nothing: the first line of code decides.
			os.write_file(path, source + body)!
			assert declared_module_in_file(path) == expected, source
		}
	}
	assert declared_module_in_file(os.join_path(root, 'missing.v')) == ''
}

// The CLI tests cover when the compiler reports this hint. The remaining
// cases exercise the filesystem rules for the hint directly.
fn test_removed_modules_layout_hint_for_migration_paths() {
	root := os.join_path(os.vtmp_dir(), 'v3_modules_migration_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	prefs := pref.new_preferences()
	hint := 'the virtual `modules/` directory is no longer searched for modules.'

	// A dotted import lives several directories deep, so moving just the leaf
	// would need a destination parent that does not exist yet. Move the whole
	// top-level module tree instead, which keeps every import path intact.
	dotted_root := os.join_path(root, 'dotted')
	write_modules_layout_module(dotted_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	write_modules_layout_main(dotted_root, 'gpu.agx.fw')
	dotted := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(dotted_root, 'main.v'))
	dotted_real := os.real_path(dotted_root)
	dotted_source := os.join_path(dotted_real, 'modules', 'gpu')
	dotted_target := os.join_path(dotted_real, 'gpu')
	assert dotted.contains(modules_layout_expected_move(dotted_source, dotted_target)), dotted

	// When the top-level destination is already taken, only the leaf can move,
	// and the command has to create the parents that move needs.
	taken_root := os.join_path(root, 'taken')
	write_modules_layout_module(taken_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	write_modules_layout_module(taken_root, os.join_path('gpu', 'other'), 'other')
	write_modules_layout_main(taken_root, 'gpu.agx.fw')
	taken := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(taken_root, 'main.v'))
	taken_real := os.real_path(taken_root)
	taken_source := os.join_path(taken_real, 'modules', 'gpu', 'agx', 'fw')
	taken_target := os.join_path(taken_real, 'gpu', 'agx', 'fw')
	taken_parent := os.join_path(taken_real, 'gpu', 'agx')
	assert taken.contains('${modules_layout_expected_mkdir(taken_parent)} && ${modules_layout_expected_move(taken_source, taken_target)}'), taken

	// When the destination itself already exists, `mv` would move the module
	// *into* it and nest it one level deeper, so the hint has to ask for a merge
	// rather than print a command that leaves the import unresolved.
	occupied_root := os.join_path(root, 'occupied')
	write_modules_layout_module(occupied_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	occupied_target_dir := os.join_path(occupied_root, 'gpu', 'agx', 'fw')
	os.mkdir_all(occupied_target_dir) or { panic(err) }
	os.write_file(os.join_path(occupied_target_dir, 'fw_d_v3_layout_never.v'), 'module fw\n') or {
		panic(err)
	}
	write_modules_layout_main(occupied_root, 'gpu.agx.fw')
	occupied := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(occupied_root, 'main.v'))
	occupied_real := os.real_path(occupied_root)
	occupied_source := os.join_path(occupied_real, 'modules', 'gpu', 'agx', 'fw')
	occupied_target := os.join_path(occupied_real, 'gpu', 'agx', 'fw')
	assert occupied.contains('merge ${os.quoted_path(occupied_source)} into the existing ${os.quoted_path(occupied_target)}'), occupied
	assert !occupied.contains('mv ${occupied_source} ${occupied_target}'), occupied

	// A file where the module directory has to go blocks the move: `mv` onto it
	// would be a rename, so the hint has to name the file instead of pretending
	// the destination is a directory to merge into.
	blocked_root := os.join_path(root, 'blocked')
	write_modules_layout_module(blocked_root, os.join_path('modules', 'helper'), 'helper')
	blocked_real_pre := os.join_path(blocked_root, 'helper')
	os.write_file(blocked_real_pre, 'not a module\n') or { panic(err) }
	write_modules_layout_main(blocked_root, 'helper')
	blocked := removed_modules_layout_hint(prefs, 'helper', os.join_path(blocked_root, 'main.v'))
	assert blocked.contains(hint), blocked
	blocked_real := os.real_path(blocked_root)
	blocked_target := os.join_path(blocked_real, 'helper')
	assert blocked.contains('move ${os.quoted_path(blocked_target)} out of the way first'), blocked
	assert !blocked.contains('merge '), blocked

	// The same for a dotted import, where the file sits on the way to the module
	// directory: `mkdir -p` cannot make a directory below a file.
	blocked_dotted_root := os.join_path(root, 'blocked_dotted')
	write_modules_layout_module(blocked_dotted_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	os.write_file(os.join_path(blocked_dotted_root, 'gpu'), 'not a module\n') or { panic(err) }
	write_modules_layout_main(blocked_dotted_root, 'gpu.agx.fw')
	blocked_dotted := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(blocked_dotted_root, 'main.v'))
	assert blocked_dotted.contains(hint), blocked_dotted
	blocked_dotted_real := os.real_path(blocked_dotted_root)
	blocked_dotted_file := os.join_path(blocked_dotted_real, 'gpu')
	assert blocked_dotted.contains('move ${os.quoted_path(blocked_dotted_file)} out of the way first'), blocked_dotted

	// The marker keeps an ancestor's legacy modules outside this project. The
	// hint must stop with the module search, even when there is no local v.mod.
	boundary_parent := os.join_path(root, 'boundary_parent')
	write_modules_layout_module(boundary_parent, os.join_path('modules', 'helper'), 'helper')
	os.write_file(os.join_path(boundary_parent, 'v.mod'), "Module { name: 'parent' }\n") or {
		panic(err)
	}
	boundary_project := os.join_path(boundary_parent, 'project')
	write_modules_layout_main(boundary_project, 'helper')
	boundary_main := os.join_path(boundary_project, 'main.v')
	before_boundary := removed_modules_layout_hint(prefs, 'helper', boundary_main)
	assert before_boundary.contains(hint), before_boundary
	os.write_file(os.join_path(boundary_project, '.v.mod.stop'), '') or { panic(err) }
	within_boundary := removed_modules_layout_hint(prefs, 'helper', boundary_main)
	assert within_boundary == '', within_boundary

	// A link in the legacy source path makes an otherwise correct `mv` operate
	// inside an external directory. Report the link as a blocker without giving
	// the user a command that would move the external module.
	linked_source_root := os.join_path(root, 'linked_source')
	linked_source_external := os.join_path(root, 'outside_source_modules')
	write_modules_layout_module(linked_source_external, 'helper', 'helper')
	os.mkdir_all(linked_source_root) or { panic(err) }
	os.symlink(linked_source_external, os.join_path(linked_source_root, 'modules')) or {
		eprintln('skipping the symlinked source cases: ${err}')
		return
	}
	write_modules_layout_main(linked_source_root, 'helper')
	linked_source := removed_modules_layout_hint(prefs, 'helper', os.join_path(linked_source_root, 'main.v'))
	assert linked_source.contains(hint), linked_source
	linked_source_real := os.real_path(linked_source_root)
	linked_source_blocker := os.join_path(linked_source_real, 'modules')
	assert linked_source.contains('migration is blocked because the legacy module source passes through ${os.quoted_path(linked_source_blocker)}, which is a link'), linked_source
	assert !linked_source.contains(modules_layout_expected_move(os.join_path(linked_source_blocker, 'helper'), os.join_path(linked_source_real, 'helper'))), linked_source

	// The same protection applies when an intermediate namespace below the real
	// `modules/` directory is the link.
	linked_namespace_root := os.join_path(root, 'linked_source_namespace')
	linked_namespace_external := os.join_path(root, 'outside_source_gpu')
	write_modules_layout_module(linked_namespace_external, os.join_path('agx', 'fw'), 'fw')
	os.mkdir_all(os.join_path(linked_namespace_root, 'modules')) or { panic(err) }
	os.symlink(linked_namespace_external, os.join_path(linked_namespace_root, 'modules', 'gpu')) or {
		panic(err)
	}
	write_modules_layout_main(linked_namespace_root, 'gpu.agx.fw')
	linked_namespace := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(linked_namespace_root, 'main.v'))
	assert linked_namespace.contains(hint), linked_namespace
	linked_namespace_real := os.real_path(linked_namespace_root)
	linked_namespace_blocker := os.join_path(linked_namespace_real, 'modules', 'gpu')
	assert linked_namespace.contains('migration is blocked because the legacy module source passes through ${os.quoted_path(linked_namespace_blocker)}, which is a link'), linked_namespace
	assert !linked_namespace.contains(modules_layout_expected_move(linked_namespace_blocker, os.join_path(linked_namespace_real, 'gpu'))), linked_namespace

	// A link where the module directory has to go is a blocker too: it looks like
	// a directory through the link, but moving into it would put the module
	// wherever the link points, which is not beside the project's v.mod.
	linked_root := os.join_path(root, 'linked')
	write_modules_layout_module(linked_root, os.join_path('modules', 'gpu', 'agx', 'fw'),
		'fw')
	link_target := os.join_path(root, 'outside_gpu')
	os.mkdir_all(os.join_path(link_target, 'agx')) or { panic(err) }
	os.symlink(link_target, os.join_path(linked_root, 'gpu')) or {
		eprintln('skipping the symlinked destination case: ${err}')
		return
	}
	write_modules_layout_main(linked_root, 'gpu.agx.fw')
	linked := removed_modules_layout_hint(prefs, 'gpu.agx.fw', os.join_path(linked_root, 'main.v'))
	assert linked.contains(hint), linked
	linked_real := os.real_path(linked_root)
	linked_blocker := os.join_path(linked_real, 'gpu')
	assert linked.contains('move ${os.quoted_path(linked_blocker)} out of the way first'), linked
	assert linked.contains('a link is where the module directory has to go'), linked
	assert !linked.contains(modules_layout_expected_mkdir(os.join_path(linked_real,
		'gpu', 'agx'))), linked
}

// The hint quotes the paths it prints and names the tool the host actually has,
// so the expectations here have to be built the same way.
fn modules_layout_expected_move(source string, target string) string {
	$if windows {
		return 'move ${os.quoted_path(source)} ${os.quoted_path(target)}'
	} $else {
		return 'mv ${os.quoted_path(source)} ${os.quoted_path(target)}'
	}
}

fn modules_layout_expected_mkdir(dir string) string {
	$if windows {
		return 'mkdir ${os.quoted_path(dir)}'
	} $else {
		return 'mkdir -p ${os.quoted_path(dir)}'
	}
}

fn write_modules_layout_module(root string, relative string, name string) {
	dir := os.join_path(root, relative)
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n') or { panic(err) }
}

fn write_modules_layout_main(root string, import_path string) {
	os.mkdir_all(root) or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\nimport ${import_path}\n\nfn main() {}\n') or {
		panic(err)
	}
}

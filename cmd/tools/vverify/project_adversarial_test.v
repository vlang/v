module main

import os
import rand

fn test_explicit_files_cannot_bypass_host_source_selection() ! {
	directory := os.join_path(os.vtmp_dir(), 'vverify_selection_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	valid := os.join_path(directory, 'valid.v')
	os.write_file(valid, 'module checked\npub fn valid() { assert true }')!
	foreign := $if windows { 'foreign_linux.c.v' } $else { 'foreign_windows.c.v' }
	for name in ['excluded_test.v', 'excluded_d_verify_missing_feature.v', foreign] {
		path := os.join_path(directory, name)
		// A directory check would silently omit this invalid function. Discovery
		// must reject it before any obligations for the other file can succeed.
		os.write_file(path, 'module checked\npub fn invalid() int { return true }')!
		load_verification_project([valid, path]) or {
			assert err.msg().contains('not selected by the host C backend'), err.msg()
			assert err.msg().contains(path), err.msg()
			continue
		}
		assert false, 'explicit file escaped host source selection: ${name}'
	}
	project := load_verification_project([directory])!
	assert project.sources.len == 1
	assert project.sources[0].file == valid
}

fn test_project_checker_uses_loaded_bytes_for_roots_and_reachable_imports() ! {
	directory := os.join_path(os.vtmp_dir(), 'vverify_snapshot_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	library := os.join_path(directory, 'helpers')
	os.mkdir(library)!
	client := os.join_path(directory, 'client.v')
	helper := os.join_path(library, 'helper.v')
	os.write_file(client, 'module client\nimport helpers\npub fn identity(value int) int { return helpers.identity(value) }')!
	os.write_file(helper, 'module helpers\npub fn identity(value int) int { return value }')!
	project := load_verification_project([directory])!
	assert project.sources.len == 2
	// Changes after discovery must not replace any source bytes sent to the checker.
	os.write_file(client, 'this is no longer valid V source')!
	os.write_file(helper, 'neither is this imported file')!
	os.write_file(os.join_path(directory, 'new_sibling.v'), 'invalid sibling added after discovery')!
	check_project_sources(project)!
}

fn test_project_snapshot_excludes_other_backend_families() ! {
	directory := os.join_path(os.vtmp_dir(), 'vverify_backend_family_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'family.v'), 'module family\npub fn value() int { return 1 }')!
	// The shared selector keeps these for a C build, but the C backend does not
	// own them. Copying them into the snapshot used to turn their duplicate
	// declarations into builder errors, while a normal build tolerates them for
	// vlib sources.
	os.write_file(os.join_path(directory, 'family.wasm.v'), 'module family\npub fn value() int { return 2 }')!
	os.write_file(os.join_path(directory, 'family.native.v'), 'module family\npub fn value() int { return 3 }')!
	project := load_verification_project([directory])!
	assert project.sources.len == 1
	assert os.file_name(project.sources[0].file) == 'family.v'
	check_project_sources(project)!
}

fn test_project_snapshot_filters_imported_backend_families() ! {
	directory := os.join_path(os.vtmp_dir(), 'vverify_family_import_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	app := os.join_path(directory, 'app')
	library := os.join_path(app, 'limits')
	os.mkdir_all(library)!
	os.write_file(os.join_path(app, 'main.v'), 'module main\nimport limits\npub fn use() int { return limits.value() }')!
	os.write_file(os.join_path(library, 'limits.v'), 'module limits\npub fn value() int { return 1 }')!
	os.write_file(os.join_path(library, 'limits.c.v'), 'module limits\npub fn other() int { return 4 }')!
	os.write_file(os.join_path(library, 'limits.wasm.v'), 'module limits\npub fn value() int { return 2 }')!
	os.write_file(os.join_path(library, 'limits.native.v'), 'module limits\npub fn value() int { return 3 }')!
	project := load_verification_project([app])!
	names := project.sources.map(os.file_name(it.file))
	assert names == ['main.v', 'limits.v', 'limits.c.v'], names.str()
	check_project_sources(project)!
}

fn test_project_checker_does_not_accept_live_repairs_to_a_bad_snapshot() ! {
	directory := os.join_path(os.vtmp_dir(), 'vverify_bad_snapshot_${rand.uuid_v4()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	client := os.join_path(directory, 'client.v')
	os.write_file(client, 'module client\npub fn identity(value int) int { return true }')!
	project := load_verification_project([client])!
	os.write_file(client, 'module client\npub fn identity(value int) int { return value }')!
	check_project_sources(project) or {
		assert err.msg().contains('V type checking failed'), err.msg()
		assert err.msg().contains(client), err.msg()
		return
	}
	assert false, 'type checking used the repaired live file instead of the discovered snapshot'
}

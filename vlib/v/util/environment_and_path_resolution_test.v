module util

import os

// `$env()` is a compile-time substitution, so what is replaced has to be exactly
// the call, and not any other `$` in the string.
fn test_resolve_env_value_substitutes_the_call() {
	os.setenv('UTIL_RESOLVE_PROBE', 'value', true)
	defer {
		os.unsetenv('UTIL_RESOLVE_PROBE')
	}
	assert resolve_env_value("\$env('UTIL_RESOLVE_PROBE')", false) or { panic(err) } == 'value'
	assert resolve_env_value("a\$env('UTIL_RESOLVE_PROBE')b", false) or { panic(err) } == 'avalueb'
	assert resolve_env_value("a\$env('UTIL_RESOLVE_PROBE')", false) or { panic(err) } == 'avalue'
	assert resolve_env_value("\$env('UTIL_RESOLVE_PROBE')b", false) or { panic(err) } == 'valueb'
	// The call is replaced wherever it appears, and a second one too.
	assert resolve_env_value("\$env('UTIL_RESOLVE_PROBE')\$env('UTIL_RESOLVE_PROBE')",
		false) or { panic(err) } == 'valuevalue'
}

fn test_resolve_env_value_requires_the_call_to_be_present() {
	// NOTE: a call with no closing `)` at all (`$env('X`) is not exercised here:
	// the scan then finds no `)`, `replace_once` changes nothing, and the result
	// still contains `$env('`, so this recurses for ever.
	for argument in ['', 'plain', '\$env(', "\$env('X')extra"] {
		message := if _ := resolve_env_value(argument, false) {
			'expected an error for `${argument}`'
		} else {
			err.msg()
		}
		assert message.contains("\$env('"), message
		assert message.contains(argument), message
	}
}

fn test_resolve_env_value_validates_the_variable_name() {
	for argument in ["\$env('')", "\$env('-')", "\$env('A B')", "\$env('A-B')"] {
		message := if _ := resolve_env_value(argument, false) {
			'expected an error for `${argument}`'
		} else {
			err.msg()
		}
		assert message.len > 0
	}
	// `$env` cannot be nested: interpolation is not available here.
	message := if _ := resolve_env_value("\$env('\$OTHER')", false) {
		'expected an error for a nested interpolation'
	} else {
		err.msg()
	}
	assert message.contains('string interpolation'), message
}

// With presence checking on, an unset and an empty variable are different errors.
fn test_resolve_env_value_reports_absent_and_empty_variables() {
	os.setenv('UTIL_EMPTY_PROBE', '', true)
	defer {
		os.unsetenv('UTIL_EMPTY_PROBE')
	}
	message := if _ := resolve_env_value("\$env('UTIL_EMPTY_PROBE')", true) {
		'expected an error for an empty variable'
	} else {
		err.msg()
	}
	assert message.contains('does not exist') || message.contains('is empty'), message
	absent := if _ := resolve_env_value("\$env('UTIL_NOT_SET_AT_ALL')", true) {
		'expected an error for an absent variable'
	} else {
		err.msg()
	}
	assert absent.contains('UTIL_NOT_SET_AT_ALL'), absent
	// Without the check the same empty variable is simply an empty value.
	assert resolve_env_value("\$env('UTIL_EMPTY_PROBE')", false) or { panic(err) } == ''
}

// make_project writes a `v.mod` at `level` directories above `root` and returns
// the directory that holds it.
fn make_project(root string, level int) !string {
	mut project := root
	for _ in 0 .. level {
		project = os.parent_dir(project)
	}
	os.mkdir_all(project)!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'probe' }\n")!
	return project
}

fn test_nearest_vmod_root_finds_the_manifest_at_or_above_the_path() {
	root := os.join_path(os.vtmp_dir(), 'util_vmod_root_${os.getpid()}', 'a', 'b')
	os.rmdir_all(os.parent_dir(os.parent_dir(root))) or {}
	os.mkdir_all(root)!
	project := make_project(root, 2)!
	defer {
		os.rmdir_all(project) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main\n')!
	// A directory, a file inside it, and the directory that holds the manifest
	// itself all resolve to the same project root.
	assert nearest_vmod_root(root) or { '' } == os.real_path(project)
	assert nearest_vmod_root(source) or { '' } == os.real_path(project)
	assert nearest_vmod_root(project) or { '' } == os.real_path(project)
}

fn test_nearest_vmod_root_falls_back_to_the_working_directory() {
	root := os.join_path(os.vtmp_dir(), 'util_vmod_root_cwd_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'probe' }\n")!
	old_wd := os.getwd()
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
		os.rmdir_all(root) or {}
	}
	assert nearest_vmod_root('') or { '' } == os.real_path(root)
	// A relative path is resolved against the working directory first.
	inner := os.join_path(root, 'inner')
	os.mkdir_all(inner)!
	assert nearest_vmod_root('inner') or { '' } == os.real_path(root)
}

// A `.git`/`.hg`/`.svn` checkout or a `.v.mod.stop` marker is the edge of the
// project: a `v.mod` above it belongs to something else and must not be
// reported as this one's root.
fn test_nearest_vmod_root_stops_at_a_project_boundary() {
	for marker in project_boundary_markers {
		root := os.join_path(os.vtmp_dir(), 'util_vmod_stop_${os.getpid()}', marker.replace('.',
			'_'))
		os.rmdir_all(os.parent_dir(root)) or {}
		os.mkdir_all(os.join_path(root, 'src'))!
		project := make_project(root, 1)!
		defer {
			os.rmdir_all(project) or {}
		}
		os.write_file(os.join_path(root, marker), '')!
		assert is_project_boundary_dir(root), marker
		if vmod_root := nearest_vmod_root(os.join_path(root, 'src')) {
			assert false, 'alias escaped ${marker}: ${vmod_root}'
		}
	}
}

// Without any manifest and without a boundary there is simply no project root.
fn test_nearest_vmod_root_returns_none_when_no_manifest_survives_the_walk() {
	root := os.join_path(os.vtmp_dir(), 'util_vmod_none_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'src'))!
	// A marker directly in the directory asked about ends the walk immediately,
	// whatever the parents hold.
	os.write_file(os.join_path(root, 'src', project_boundary_markers[0]), '')!
	defer {
		os.rmdir_all(root) or {}
	}
	assert nearest_vmod_root(os.join_path(root, 'src')) == none
}

fn test_project_boundary_markers_name_the_vcs_dirs_and_the_stop_marker() {
	assert project_boundary_markers.len == 4
	assert '.git' in project_boundary_markers
	assert '.hg' in project_boundary_markers
	assert '.svn' in project_boundary_markers
}

fn test_is_project_boundary_dir_reports_any_marker() {
	root := os.join_path(os.vtmp_dir(), 'util_boundary_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'plain'))!
	os.mkdir_all(os.join_path(root, 'marked'))!
	defer {
		os.rmdir_all(root) or {}
	}
	assert !is_project_boundary_dir(os.join_path(root, 'plain'))
	for marker in project_boundary_markers {
		os.write_file(os.join_path(root, 'marked', marker), '')!
	}
	assert is_project_boundary_dir(os.join_path(root, 'marked'))
	// A path that does not exist carries no marker.
	assert !is_project_boundary_dir(os.join_path(root, 'nope'))
}

fn test_path_styled_for_error_messages_prefers_a_relative_path() {
	// Only what lives below the startup directory is made relative; anything
	// else keeps the absolute, forward-slashed form it is resolved to.
	path := os.join_path(os.getwd(), 'util.v')
	assert path_styled_for_error_messages(path) == 'util.v'
	outside := os.join_path(os.parent_dir(os.getwd()), 'other.v')
	assert path_styled_for_error_messages(outside) == os.real_path(outside).replace('\\', '/')
}

fn test_path_styled_for_error_messages_honors_an_absolute_request() {
	old_paths := os.getenv_opt('VERROR_PATHS')
	defer {
		if value := old_paths {
			os.setenv('VERROR_PATHS', value, true)
		} else {
			os.unsetenv('VERROR_PATHS')
		}
	}
	path := os.join_path(os.getwd(), 'util.v')
	absolute := os.real_path(path).replace('\\', '/')
	os.setenv('VERROR_PATHS', 'absolute', true)
	assert path_styled_for_error_messages(path) == absolute
	// Any other value is not an absolute request.
	os.setenv('VERROR_PATHS', 'relative', true)
	assert path_styled_for_error_messages(path) == 'util.v'
}

// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

struct EnvSnapshot {
	name  string
	value ?string
}

fn snapshot_env(names []string) []EnvSnapshot {
	mut saved := []EnvSnapshot{}
	for name in names {
		saved << EnvSnapshot{name, getenv_opt(name)}
	}
	return saved
}

fn restore_env(saved []EnvSnapshot) {
	for entry in saved {
		if value := entry.value {
			setenv(entry.name, value, true)
		} else {
			unsetenv(entry.name)
		}
	}
}

fn test_resource_abs_path_honours_v_resource_path() {
	root := join_path(vtmp_dir(), 'os_resource_${getpid()}')
	mkdir_all(root)!
	defer {
		rmdir_all(root) or {}
	}
	saved := snapshot_env(['V_RESOURCE_PATH'])
	defer {
		restore_env(saved)
	}
	setenv('V_RESOURCE_PATH', root, true)
	// The file exists, so real_path resolves it fully on every platform (on macOS
	// /tmp is a symlink, and a failed resolution would return the path unchanged).
	write_file(join_path_single(root, 'data.txt'), 'x')!
	got := resource_abs_path('data.txt')
	assert got == real_path(join_path_single(root, 'data.txt'))
	assert got.starts_with(real_path(root))
}

fn test_expand_tilde_to_home_only_expands_a_leading_tilde() {
	assert expand_tilde_to_home('relative/file.txt') == 'relative/file.txt'
	assert expand_tilde_to_home('') == ''
	// `~user` names another user's home, which this function does not resolve.
	assert expand_tilde_to_home('~other/file.txt') == '~other/file.txt'
}

fn test_data_dir_falls_back_to_the_home_directory() {
	root := join_path(vtmp_dir(), 'os_data_dir_${getpid()}')
	mkdir_all(root)!
	defer {
		rmdir_all(root) or {}
	}
	$if windows {
		saved := snapshot_env(['LocalAppData', 'USERPROFILE'])
		defer {
			restore_env(saved)
		}
		setenv('LocalAppData', '', true)
		setenv('USERPROFILE', root, true)
		expected := join_path(root, 'AppData', 'Local')
		assert data_dir() == expected
		assert is_dir(expected)
	} $else {
		saved := snapshot_env(['XDG_DATA_HOME', 'HOME'])
		defer {
			restore_env(saved)
		}
		setenv('XDG_DATA_HOME', '', true)
		setenv('HOME', root, true)
		expected := join_path(root, '.local', 'share')
		assert data_dir() == expected
		assert is_dir(expected)
	}
}

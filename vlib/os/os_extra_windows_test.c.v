// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

struct SavedEnvValue {
	name  string
	value ?string
}

fn save_env_values(names []string) []SavedEnvValue {
	mut saved := []SavedEnvValue{}
	for name in names {
		saved << SavedEnvValue{name, getenv_opt(name)}
	}
	return saved
}

fn restore_env_values(saved []SavedEnvValue) {
	for entry in saved {
		if value := entry.value {
			setenv(entry.name, value, true)
		} else {
			unsetenv(entry.name)
		}
	}
}

fn test_readlink_fails_on_a_non_reparse_point() {
	// '.' is a real directory, not a symbolic link or junction. The Win32 error
	// is ERROR_NOT_A_REPARSE_POINT (4390).
	readlink('.') or {
		assert err.code() == 4390
		return
	}
	assert false, 'readlink must fail on a non-link'
}

fn test_chown_is_not_implemented_on_windows() {
	chown('.', 0, 0) or {
		assert err.msg() == 'os.chown() not implemented for Windows'
		return
	}
	assert false, 'chown must fail on windows'
}

fn test_user_home_dir_falls_back_to_homedrive_and_homepath() {
	saved := save_env_values(['USERPROFILE', 'HOMEDRIVE', 'HOMEPATH'])
	defer {
		restore_env_values(saved)
	}
	setenv('USERPROFILE', '', true)
	setenv('HOMEDRIVE', 'C:', true)
	setenv('HOMEPATH', '\\Users\\fallback', true)
	assert user_home_dir()! == 'C:\\Users\\fallback'
}

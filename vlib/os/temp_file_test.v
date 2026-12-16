// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module os

fn test_create_temp_file() {
	dir := join_path(temp_dir(), 'v_temp_file_test_${getpid()}')
	mkdir_all(dir)!
	defer {
		rmdir_all(dir) or {}
	}
	mut seen := map[string]bool{}
	mut paths := []string{}
	for i in 0 .. 8 {
		path, file := create_temp_file(dir)!
		mut f := file
		assert f.is_opened
		assert exists(path)
		assert !seen[path]
		seen[path] = true
		paths << path
		expected := 'content ${i}'
		f.write_string(expected)!
		f.seek(0, .start)!
		mut bytes := []u8{len: expected.len}
		assert f.read(mut bytes)! == expected.len
		assert bytes.bytestr() == expected
		f.close()
	}
	for i, path in paths {
		assert read_file(path)! == 'content ${i}'
		$if !windows {
			s := stat(path)!
			assert s.mode & 0o777 == 0o600
		}
	}
	// The default directory is temp_dir().
	path, file := create_temp_file('')!
	assert path.starts_with(temp_dir())
	mut f := file
	f.close()
	rm(path)!
}

fn test_create_temp_file_rejects_missing_dir() {
	dir := join_path(temp_dir(), 'v_temp_file_missing_${getpid()}')
	if path, f := create_temp_file(dir) {
		assert false, 'created ${path} (fd ${f.fd}) in a missing directory'
	} else {
		assert err.msg().contains('is not a directory')
	}
}

const short_tmp = 'C:\\short\\tmp'
const long_tmp = 'C:\\' + 'd'.repeat(windows_temp_env_max_len)

fn fixed_candidates(list []string) fn (string, string) []string {
	return fn [list] (name string, value string) []string {
		return list
	}
}

fn test_short_first_variable_needs_no_change() {
	// GetTempPathW stops at TMP, so a long TEMP behind a short TMP is never read.
	env := {
		'TMP':  short_tmp
		'TEMP': long_tmp
	}
	assert windows_temp_env_change(env, fixed_candidates(['C:\\x'])) == none
}

fn test_boundary_is_max_path() {
	at_limit := 'C:\\' + 'd'.repeat(windows_temp_env_max_len - 3)
	assert at_limit.len == 260
	assert windows_temp_env_change({
		'TMP': at_limit
	}, fixed_candidates(['C:\\x'])) == none
	past_limit := at_limit + 'd'
	change := windows_temp_env_change({
		'TMP': past_limit
	}, fixed_candidates(['C:\\x'])) or {
		assert false, 'a 261 character TMP must be replaced'
		return
	}
	assert change == TempEnvChange{'TMP', 'C:\\x'}
}

fn test_long_tmp_takes_the_first_candidate_that_fits() {
	change := windows_temp_env_change({
		'TMP': long_tmp
	}, fixed_candidates(['', long_tmp, 'C:\\fits'])) or {
		assert false
		return
	}
	assert change == TempEnvChange{'TMP', 'C:\\fits'}
}

fn test_long_temp_is_replaced_when_tmp_is_unset() {
	change := windows_temp_env_change({
		'TEMP':        long_tmp
		'USERPROFILE': long_tmp
	}, fixed_candidates(['C:\\fits'])) or {
		assert false
		return
	}
	assert change == TempEnvChange{'TEMP', 'C:\\fits'}
}

fn test_long_userprofile_is_kept_and_tmp_takes_the_replacement() {
	change := windows_temp_env_change({
		'USERPROFILE': long_tmp
	}, fixed_candidates(['C:\\fits'])) or {
		assert false
		return
	}
	assert change == TempEnvChange{'TMP', 'C:\\fits'}
}

fn test_no_variable_set_needs_no_change() {
	assert windows_temp_env_change(map[string]string{}, fixed_candidates(['C:\\x'])) == none
}

fn test_length_counts_utf16_units() {
	// U+1F600 is one rune, four UTF-8 bytes and two UTF-16 units.
	assert windows_utf16_len('\U0001F600') == 2
	assert windows_utf16_len('é') == 1
	// 129 such runes are 258 units, plus `C:\` is 261: past the limit, although it is
	// only 132 runes.
	value := 'C:\\' + '\U0001F600'.repeat(129)
	assert windows_temp_env_change({
		'TMP': value
	}, fixed_candidates(['C:\\x'])) or { TempEnvChange{} } == TempEnvChange{'TMP', 'C:\\x'}
	// 200 two-byte runes are 403 bytes but only 203 units: within the limit.
	accented := 'C:\\' + 'é'.repeat(200)
	assert accented.len > windows_temp_env_max_len
	assert windows_temp_env_change({
		'TMP': accented
	}, fixed_candidates(['C:\\x'])) == none
}

fn test_entries_fix_replaces_a_case_insensitive_entry() {
	env := ['Path=C:\\bin', 'tmp=${long_tmp}', 'TEMP=${short_tmp}']
	fixed := windows_temp_env_entries_fix(env, fixed_candidates(['C:\\fits']))
	assert fixed == ['Path=C:\\bin', 'TEMP=${short_tmp}', 'TMP=C:\\fits']
	assert windows_temp_env_entries_fix(fixed, fixed_candidates(['C:\\other'])) == fixed
}

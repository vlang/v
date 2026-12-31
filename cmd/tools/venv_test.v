import os
import json2
import v.cmdexec

// Keep the launcher environment but skip optimizing the short-lived fixture tool.
const env_args = ['-no-prod-options', 'env']

// reported_settings is every name `v env` documents. The count matters as much
// as the names: a name added without a test line here would pass unnoticed.
const reported_settings = ['VEXE', 'VROOT', 'VOS', 'VARCH', 'VVERSION', 'VMODULES', 'VTMP', 'V3CACHE',
	'VTOOLS_CACHE_DIR', 'VCACHE', 'VFLAGS', 'VOSARGS', 'CC', 'CFLAGS', 'LDFLAGS', 'VJOBS',
	'VERROR_PATHS', 'VCOLORS', 'VCOVDIR', 'VSTARTUP', 'VQUIET']

// name_and_quoted_value splits one `NAME="value"` line into its two halves.
fn name_and_quoted_value(line string) ![]string {
	at := line.index('=') or { return error('no `=` in `${line}`') }
	return [line[..at], line[at + 1..]]
}

fn test_env_rejects_an_unknown_setting() {
	res := os.exec([@VEXE, ...env_args, 'VNOT_A_REAL_SETTING'])
	assert res.exit_code == 1
	assert res.output.contains('unknown setting `VNOT_A_REAL_SETTING`.'), res.output
	assert res.output.contains('Known settings:'), res.output
}

fn test_env_json_reports_the_same_settings_as_the_text_output() {
	text := os.exec([@VEXE, ...env_args])
	assert text.exit_code == 0, text.output
	json_res := os.exec([@VEXE, ...env_args, '-json'])
	assert json_res.exit_code == 0, json_res.output
	reported := json2.decode[map[string]string](json_res.output) or {
		panic('cannot decode ${json_res.output}: ${err}')
	}
	lines := text.output.trim_space().split_into_lines()
	assert lines.len == reported_settings.len, text.output
	assert reported.len == reported_settings.len, json_res.output
	mut seen := map[string]bool{}
	for line in lines {
		parts := name_and_quoted_value(line)!
		name := parts[0]
		assert name in reported_settings && name !in seen, line
		seen[name] = true
		assert parts[1].starts_with('"') && parts[1].ends_with('"'), line
		assert name in reported, '${name} is missing from the json output'
		assert reported[name] == json2.decode[string](parts[1])!, '${name} differs between the two outputs'
	}
}

fn test_env_json_values_match_the_single_setting_output() {
	all := os.exec([@VEXE, ...env_args, '--json'])
	assert all.exit_code == 0, all.output
	reported := json2.decode[map[string]string](all.output) or { panic(err) }
	for name in ['VROOT', 'VMODULES', 'VTMP', 'VOS', 'VARCH'] {
		one := os.exec([@VEXE, ...env_args, '${name}'])
		assert one.exit_code == 0, one.output
		value := one.output.trim_space()
		assert reported[name] == value, name
		if name == 'VROOT' {
			assert value != ''
			assert os.is_dir(os.join_path(value, 'vlib', 'v')), value
		} else if name == 'VMODULES' {
			assert value == os.vmodules_dir()
			assert one.output.count('\n') == 1, one.output
			assert !one.output.contains('"')
		}
	}
}

fn cached_venv_executable(output string) ?string {
	for line in output.split_into_lines() {
		for prefix in ['> reusing the cached `venv` at `',
			'> recompiling `venv`, because there is no cached binary at `'] {
			if line.starts_with(prefix) && line.ends_with('`') && line.len > prefix.len + 1 {
				path := line[prefix.len..line.len - 1]
				if os.is_executable(path) {
					return path
				}
			}
		}
	}
	return none
}

fn test_env_quoted_values_round_trip_quotes_and_control_characters() {
	help := cmdexec.run_in_merged_with_env(@VEXE, [...env_args, '--help'], os.getwd(), {
		'VTOOLS_CACHE_VERBOSE': '1'
	})
	assert help.exit_code == 0, help.output
	assert help.output.contains('Usage: v env [options] [NAME]'), help.output
	assert help.output.contains('json'), help.output

	// CFLAGS below is test data. Resolve the binary before setting it.
	suffix := $if windows { '.exe' } $else { '' }
	fixture := os.join_path(os.vtmp_dir(), 'venv_escape_test_${os.getpid()}${suffix}')
	tool := cached_venv_executable(help.output) or {
		built := os.exec([@VEXE, '-o', fixture, os.join_path(@VEXEROOT, 'cmd/tools/venv.v')])
		assert built.exit_code == 0, built.output
		fixture
	}
	defer { os.rm(fixture) or {} }
	previous := os.getenv_opt('CFLAGS')
	defer {
		if old := previous { os.setenv('CFLAGS', old, true) } else { os.unsetenv('CFLAGS') }
	}
	flags := '-DNAME="hello world"\n-DPATH=C:\\build\tsecond\rline' + u8(1).ascii_str()
	os.setenv('CFLAGS', flags, true)
	text := os.exec(['${tool}'])
	assert text.exit_code == 0, text.output
	lines := text.output.trim_space().split_into_lines()
	assert lines.len == reported_settings.len, text.output
	mut encoded_flags := ''
	for line in lines {
		parts := name_and_quoted_value(line)!
		if parts[0] == 'CFLAGS' { encoded_flags = parts[1] }
	}
	assert json2.decode[string](encoded_flags)! == flags
	all := os.exec(['${tool}', '-json'])
	assert all.exit_code == 0, all.output
	reported := json2.decode[map[string]string](all.output)!
	assert reported['CFLAGS'] == flags
	one := os.exec(['${tool}', 'CFLAGS'])
	assert one.exit_code == 0, one.output
	assert one.output == flags + '\n'
}

fn test_env_cc_default_and_override() {
	previous := os.getenv_opt('CC')
	defer {
		if old := previous { os.setenv('CC', old, true) } else { os.unsetenv('CC') }
	}
	os.unsetenv('CC')
	for expected in ['cc', 'clang'] {
		if expected != 'cc' {
			os.setenv('CC', expected, true)
		}
		one := os.exec([@VEXE, ...env_args, 'CC'])
		assert one.exit_code == 0, one.output
		assert one.output.trim_space() == expected
		text := os.exec([@VEXE, ...env_args])
		assert text.exit_code == 0, text.output
		assert 'CC="${expected}"' in text.output.split_into_lines()
		all := os.exec([@VEXE, ...env_args, '-json'])
		assert all.exit_code == 0, all.output
		reported := json2.decode[map[string]string](all.output)!
		assert reported['CC'] == expected
	}
}

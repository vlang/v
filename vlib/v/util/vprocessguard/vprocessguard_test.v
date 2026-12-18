module vprocessguard

import os

fn ask_no(_ []Running) bool {
	return false
}

fn ask_yes(_ []Running) bool {
	return true
}

fn kill_ok(_ int) bool {
	return true
}

fn kill_fail(_ int) bool {
	return false
}

fn sample_list() []Running {
	return [
		Running{ pid: 11, name: 'vmcp', path: 'C:\\cache\\vmcp.exe' },
		Running{ pid: 12, name: 'vls', path: 'C:\\cache\\vls.exe' },
	]
}

fn test_parse_options_without_flags_keeps_all_arguments() {
	parsed := parse_options(['up', '-v'])!
	assert parsed.opts.skip_check == false
	assert parsed.opts.auto_kill == false
	assert parsed.rest == ['up', '-v']
}

fn test_parse_options_skip_flag() {
	parsed := parse_options(['wipe-cache', no_mcp_flag])!
	assert parsed.opts.skip_check
	assert !parsed.opts.auto_kill
	assert parsed.rest.len == 1
}

fn test_parse_options_auto_kill_flag() {
	parsed := parse_options([kill_mcp_flag, 'clean', '.'])!
	assert parsed.opts.auto_kill
	assert !parsed.opts.skip_check
	assert parsed.rest == ['clean', '.']
}

fn test_parse_options_refuses_both_flags() {
	if _ := parse_options([no_mcp_flag, kill_mcp_flag]) {
		assert false, 'both flags must be an error'
	} else {
		assert err.msg().contains('cannot be used together'), err.msg()
	}
}

fn test_stop_managed_with_no_processes_does_nothing() {
	result := stop_managed([], Options{}, true, ask_yes, kill_ok)
	assert result.stopped.len == 0
	assert !result.declined
}

fn test_stop_managed_with_skip_check_does_nothing() {
	result := stop_managed(sample_list(), Options{ skip_check: true }, true, ask_yes, kill_ok)
	assert result.skipped
	assert result.stopped.len == 0
}

fn test_stop_managed_non_interactive_never_kills_without_flag() {
	result := stop_managed(sample_list(), Options{}, false, ask_yes, kill_ok)
	assert result.non_interactive
	assert result.stopped.len == 0
}

fn test_stop_managed_declined_prompt_kills_nothing() {
	result := stop_managed(sample_list(), Options{}, true, ask_no, kill_ok)
	assert result.declined
	assert result.stopped.len == 0
}

fn test_stop_managed_confirmed_prompt_stops_every_process() {
	result := stop_managed(sample_list(), Options{}, true, ask_yes, kill_ok)
	assert result.stopped.len == 2
	assert !result.declined
	assert result.stopped[0].pid == 11
	assert result.stopped[1].pid == 12
}

fn test_stop_managed_auto_kill_works_non_interactively() {
	result := stop_managed(sample_list(), Options{ auto_kill: true }, false, ask_no, kill_ok)
	assert result.stopped.len == 2
	assert result.stopped[0].pid == 11
}

fn test_stop_managed_reports_failed_kills() {
	result := stop_managed(sample_list(), Options{}, true, ask_yes, kill_fail)
	assert result.stopped.len == 0
	assert result.failed.len == 2
	assert result.failed[0].pid == 11
}

fn test_managed_roots_include_env_root_but_not_vls_folder() {
	previous := os.getenv_opt('VTOOLS_CACHE_DIR')
	defer {
		if old := previous {
			os.setenv('VTOOLS_CACHE_DIR', old, true)
		} else {
			os.unsetenv('VTOOLS_CACHE_DIR')
		}
	}
	os.setenv('VTOOLS_CACHE_DIR', 'D:\\custom-tools', true)
	roots := managed_roots()
	assert roots.any(it.ends_with('custom-tools'))
	assert !roots.any(it.ends_with(os.join_path(os.home_dir(), '.vls', 'bin')))
}

fn test_parse_options_stops_at_end_of_options_delimiter() {
	parsed := parse_options(['clean', '--', '--kill-mcp'])!
	assert !parsed.opts.auto_kill
	assert !parsed.opts.skip_check
	assert parsed.rest == ['clean', '--', '--kill-mcp']
}

fn test_parse_options_consumes_only_flags_before_delimiter() {
	parsed := parse_options(['--kill-mcp', 'clean', '--', '--no-mcp'])!
	assert parsed.opts.auto_kill
	assert !parsed.opts.skip_check
	assert parsed.rest == ['clean', '--', '--no-mcp']
}

fn test_path_in_roots_matches_executable_under_managed_directory() {
	roots := ['C:\\cache\\v\\tools']
	assert path_in_roots('C:\\cache\\v\\tools\\vmcp.exe', roots)
	assert path_in_roots('C:\\cache\\v\\tools', roots)
}

fn test_path_in_roots_rejects_sibling_directory() {
	roots := ['C:\\cache\\v\\tools']
	assert !path_in_roots('C:\\cache\\v\\tools-backup\\editor.exe', roots)
}

fn test_path_in_roots_matches_exact_binary_but_not_extended_name() {
	roots := ['C:\\project\\app.exe']
	assert path_in_roots('C:\\project\\app.exe', roots)
	assert !path_in_roots('C:\\project\\app.exe-helper.exe', roots)
}

fn test_path_in_roots_ignores_case_and_separator_style() {
	roots := ['c:/cache/v/tools/']
	assert path_in_roots('C:\\CACHE\\V\\TOOLS\\vmcp.exe', roots)
	assert !path_in_roots('C:\\CACHE\\V\\TOOLS-BACKUP\\vmcp.exe', roots)
}

fn test_path_in_roots_rejects_empty_exe() {
	assert !path_in_roots('', ['C:\\cache'])
	assert !path_in_roots('   ', ['C:\\cache'])
}

fn test_explicit_outputs_do_not_include_other_tools() {
	assert exact_outputs(sample_list(), []).len == 0
	matched := exact_outputs(sample_list(), ['C:/cache/vls.exe'])
	assert matched.len == 1
	assert matched[0].pid == 12
	assert exact_outputs(sample_list(), ['C:/cache']).len == 0
}

fn test_cache_guard_checks_the_slot_and_executable() {
	roots := ['C:/tools']
	folder := 'C:/tools/vmcp-' + 'a'.repeat(64) + '.0'
	assert cache_entry_matches(folder + '/vmcp.exe', roots)
	assert !cache_entry_matches(folder + '/editor.exe', roots)
	assert !cache_entry_matches('C:/tools/editor.exe', roots)
	assert !cache_entry_matches('C:/tools/vmcp-backup/vmcp.exe', roots)
}

// The guard has to list a running process with whichever PowerShell PATH has, pwsh alone included.
fn test_discover_outputs_works_with_each_powershell_on_path() ! {
	$if !windows {
		return
	}
	mut folders := []string{}
	windows_powershell := os.join_path(os.getenv('SystemRoot'), 'System32', 'WindowsPowerShell',
		'v1.0')
	if os.is_file(os.join_path(windows_powershell, 'powershell.exe')) {
		folders << windows_powershell
	}
	if pwsh := os.find_abs_path_of_executable('pwsh.exe') {
		folders << os.dir(pwsh)
	} else {
		eprintln('> ${@FN}: pwsh.exe is not on PATH, so it is not tried')
	}
	assert folders.len > 0
	folders << folders.join(os.path_delimiter)
	root := os.join_path(os.real_path(os.vtmp_dir()), 'vprocessguard_pwsh_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	program := os.join_path(root, 'guarded.exe')
	os.cp(os.find_abs_path_of_executable('ping.exe')!, program)!
	// This program shows what the guard prints, and is built while PATH still has a C compiler.
	source := os.join_path(root, 'guard.v')
	os.write_file(source, 'import v.util.vprocessguard

found := vprocessguard.discover_outputs(arguments()[1..], vprocessguard.Options{})
println("found \${found.len}")
')!
	guard := os.join_path(root, 'guard.exe')
	build := os.exec([@VEXE, '-o', guard, source])
	assert build.exit_code == 0, build.output
	old_path := os.getenv('PATH')
	defer { os.setenv('PATH', old_path, true) }
	mut process := os.new_process(program)
	process.set_args(['-n', '60', '127.0.0.1'])
	process.set_redirect_stdio()
	process.run()
	defer {
		process.signal_kill()
		process.wait()
		process.close()
	}
	assert process.is_alive()
	for path in folders {
		os.setenv('PATH', path, true)
		found := discover_outputs([program], Options{})
		assert found.map(it.pid) == [process.pid], path
		assert discover_outputs([os.join_path(root, 'other.exe')], Options{}).len == 0, path
	}
	// Without any PowerShell the guard says so and finds nothing, and its caller goes on.
	os.setenv('PATH', root, true)
	result := os.exec([guard, program])
	assert result.exit_code == 0, result.output
	assert result.output.contains('neither powershell.exe nor pwsh.exe was found on PATH'), result.output
	assert result.output.contains('found 0'), result.output
}

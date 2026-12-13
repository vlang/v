module vshare

import os
import time

fn test_share_url_from_response_accepts_successful_response() {
	url := share_url_from_response(200, '{"hash":"21cf286fdb","error":""}')!
	assert url == 'https://play.vlang.io/p/21cf286fdb'
}

fn test_share_url_from_response_reports_http_errors() {
	if url := share_url_from_response(502, 'error code: 502') {
		assert false, 'expected an error, got ${url}'
	} else {
		assert err.msg() == 'Failed to share code: playground returned HTTP 502: error code: 502'
	}
}

fn test_share_url_from_response_reports_malformed_json() {
	if url := share_url_from_response(200, 'error code: 502') {
		assert false, 'expected an error, got ${url}'
	} else {
		assert err.msg().starts_with('Failed to decode playground response:')
	}
}

fn test_share_url_from_response_reports_api_errors() {
	if url := share_url_from_response(200, '{"hash":"","error":"snippet was not saved"}') {
		assert false, 'expected an error, got ${url}'
	} else {
		assert err.msg() == 'Failed to share code: snippet was not saved'
	}
}

fn test_share_url_from_response_requires_hash() {
	if url := share_url_from_response(200, '{"hash":"","error":""}') {
		assert false, 'expected an error, got ${url}'
	} else {
		assert err.msg() == 'Failed to share code: playground response did not include a hash'
	}
}

fn test_copy_to_clipboard_with_commands_returns_false_without_candidates() {
	assert copy_to_clipboard_with_commands('https://play.vlang.io/p/test', []) == false
}

fn test_copy_to_clipboard_with_commands_uses_the_first_working_command() {
	test_dir := os.join_path(os.vtmp_dir(), 'vshare_test_${os.getpid()}_${time.now().unix_micro()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	output_path := os.join_path(test_dir, 'clipboard.out')
	fake_clip := os.join_path(test_dir, fake_clipboard_executable_name())
	os.write_file(fake_clip, fake_clipboard_script())!
	$if !windows {
		os.chmod(fake_clip, 0o700)!
	}
	original_path := os.getenv('PATH')
	original_output_path := os.getenv('VSHARE_TEST_OUTPUT')
	new_path := if original_path.len == 0 {
		test_dir
	} else {
		'${test_dir}${os.path_delimiter}${original_path}'
	}
	os.setenv('PATH', new_path, true)
	os.setenv('VSHARE_TEST_OUTPUT', output_path, true)
	defer {
		os.setenv('PATH', original_path, true)
		if original_output_path.len == 0 {
			os.unsetenv('VSHARE_TEST_OUTPUT')
		} else {
			os.setenv('VSHARE_TEST_OUTPUT', original_output_path, true)
		}
	}
	assert copy_to_clipboard_with_commands('https://play.vlang.io/p/test', [
		ClipboardCommand{
			executable: 'missing-clipboard-command'
			args:       []string{}
		},
		ClipboardCommand{
			executable: if os.user_os() == 'windows' {
				'cmd.exe'
			} else {
				fake_clipboard_executable_name()
			}
			args:       if os.user_os() == 'windows' {
				['/d', '/c', fake_clipboard_executable_name()]
			} else {
				[]string{}
			}
		},
	])
	output := os.read_file(output_path)!
	$if windows {
		assert output.trim_right('\r\n') == 'https://play.vlang.io/p/test'
	} $else {
		assert output == 'https://play.vlang.io/p/test'
	}
}

fn fake_clipboard_executable_name() string {
	$if windows {
		return 'fakeclip.bat'
	} $else {
		return 'fakeclip'
	}
}

fn fake_clipboard_script() string {
	$if windows {
		return '@echo off\r\nmore > "%VSHARE_TEST_OUTPUT%"\r\n'
	} $else {
		return '#!/bin/sh\ncat > "\$VSHARE_TEST_OUTPUT"\n'
	}
}

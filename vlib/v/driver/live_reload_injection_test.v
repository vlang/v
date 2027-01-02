module driver

import os
import v.parser
import v.pref

fn live_reload_injection_fixture(root string, vexe string, opts []string) !string {
	source := os.join_path(root, 'counter.v')
	os.write_file(source, '@[live]\nfn counter() int { return 1 }\n')!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0
	return v_live_reload_source(a, source, vexe, opts, root)
}

const live_reload_injection_stubs = '
fn counter() int { return 1 }
fn live_page_alloc() voidptr { return unsafe { malloc(4) } }
fn live_page_failed(p voidptr) bool { return p == unsafe { nil } }
fn live_page_free(p voidptr) { unsafe { free(p) } }
fn live_page_protect_rx(p voidptr) bool { return p != unsafe { nil } }
fn live_page_flush(p voidptr, size uint) { assert size == 4 }
'

// The generated reloader must embed an exact argument vector and execute it
// without a shell, and must escape every byte that could break out of a
// generated V string literal.
fn test_live_reload_generated_command_escapes_untrusted_literals() {
	assert v_v_string_literal('\x00\x01') == '"\\x00\\x01"'
	assert v_v_string_literal('a" & calc & "') == '"a\\" & calc & \\""'
	assert v_v_string_literal('a$(whoami)') == '"a\\$(whoami)"'

	root := os.join_path(os.vtmp_dir(), 'live_literal_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	vexe := os.join_path(root, 'my "v" exe.exe')
	cmd_payload := 'a" & calc & "'
	posix_payload := "'; touch /tmp/pwned; '"
	nul_payload := 'nul\x00value'
	generated := live_reload_injection_fixture(root, vexe, [
		'-d',
		cmd_payload,
		'-path',
		posix_payload,
		'-cc',
		nul_payload,
	])!
	assert !generated.contains('C.system')
	assert generated.contains('os.exec(live_cmd)')
	assert generated.contains('const live_command_args = [')
	assert generated.contains(v_v_string_literal(vexe))
	assert generated.contains(v_v_string_literal(cmd_payload))
	assert generated.contains(v_v_string_literal(posix_payload))
	assert generated.contains(v_v_string_literal(nul_payload))
	assert generated.contains('\\x00')
	assert !generated.contains('\x00')
}

fn test_live_reload_injection_payload_stays_an_argument() {
	$if windows {
		root := os.join_path(os.vtmp_dir(), 'live_injection_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		marker := os.join_path(root, 'pwned')
		payload := 'a" & echo injected > "${marker}" & "'
		script := os.join_path(root, 'build.bat')
		os.write_file(script, '@echo off\r\n')!
		vexe_payload := '${script} & echo injected > ${marker} & rem'
		generated := live_reload_injection_fixture(root, vexe_payload, ['-d', payload])!
		assert !generated.contains('C.system')
		assert generated.contains('os.exec(live_cmd)')
		program := os.join_path(root, 'probe.c.v')
		os.write_file(program, generated + live_reload_injection_stubs + '
fn main() {
	live_mtime = 0
	live_reload_check()
}
')!
		result := os.exec([@VEXE, '-enable-globals', 'run', program])
		assert result.exit_code == 0, result.output
		assert !os.exists(marker), 'cmd.exe executed the injected payload'
	}
	$if linux || macos {
		root := os.join_path(os.vtmp_dir(), 'live_injection_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'counter.v')
		marker := os.join_path(root, 'pwned')
		args_log := os.join_path(root, 'args')
		cmd_payload := 'a" & touch "${marker}" & "'
		posix_payload := "'; touch '${marker}'; '"
		script := os.join_path(root, 'build.sh')
		os.write_file(script, r'set -eu
printf "%s\n" "$@" > "$LIVE_ARGS"
while [ "$#" -gt 0 ]; do
	if [ "$1" = "-o" ]; then printf data > "$2"; exit 0; fi
	shift
done
exit 1
')!
		generated := live_reload_injection_fixture(root, '/bin/sh', [
			script,
			'-d',
			cmd_payload,
			'-path',
			posix_payload,
		])!
		assert generated.contains(v_v_string_literal(cmd_payload))
		assert generated.contains(v_v_string_literal(posix_payload))
		program := os.join_path(root, 'probe.c.v')
		os.write_file(program, generated + live_reload_injection_stubs + '
fn main() {
	os.setenv("LIVE_ARGS", os.args[1], true)
	live_mtime = 0
	live_reload_check()
	assert live_failures == 0
	assert live_code_pages.len == 1
	live_page_free(live_code_pages[0])
}
')!
		result := os.exec([@VEXE, '-enable-globals', 'run', program, args_log])
		assert result.exit_code == 0, result.output
		assert !os.exists(marker), 'shell executed the injected payload'
		logged := os.read_lines(args_log)!
		assert cmd_payload in logged
		assert posix_payload in logged
	}
}

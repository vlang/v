module driver

import os
import v.parser
import v.pref

// Exercise the generated reload loop without executing any replacement code.
// A fake compiler succeeds only on attempt five. After five failed attempts on the
// same modification time the reloader waits; a new modification retries again.
fn test_live_reload_retries_until_the_source_changes_again() {
	$if linux || macos {
		root := os.join_path(os.vtmp_dir(), 'live reload ${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'counter.v')
		os.write_file(source, '@[live]\nfn counter() int { return 1 }\n')!
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_file(source)
		assert p.diagnostics.len == 0
		script := os.join_path(root, 'build.sh')
		os.write_file(script, r'set -eu
echo try >> "$LIVE_ROOT/attempts"
test "$#" -eq 6
test "$4" = "-o"
test "$(dirname "$5")" = "$LIVE_ROOT"
test "$(wc -l < "$LIVE_ROOT/attempts")" -eq 5 || exit 1
printf data > "$5"
')!
		generated := v_live_reload_source(a, source, '/bin/sh', [script], root)
		assert generated.len > 0
		assert !generated.contains('vtmp_dir')
		assert !generated.contains('join_path')
		program := os.join_path(root, 'probe.c.v')
		os.write_file(program, generated + '
fn counter() int { return 1 }
fn live_page_alloc() voidptr { return unsafe { malloc(4) } }
fn live_page_failed(p voidptr) bool { return p == unsafe { nil } }
fn live_page_free(p voidptr) { unsafe { free(p) } }
fn live_page_protect_rx(p voidptr) bool { return p != unsafe { nil } }
fn live_page_flush(p voidptr, size uint) { assert size == 4 }
fn attempts() int {
	return os.read_lines(os.join_path(os.args[1], "attempts")) or { []string{} }.len
}
fn main() {
	os.setenv("LIVE_ROOT", os.args[1], true)
	for attempt in 1 .. 13 {
		live_mtime = 0
		live_reload_check()
		if attempt == 5 {
			assert live_failures == 0
			assert live_code_pages.len == 1
		}
		assert attempts() == if attempt <= 10 { attempt } else { 10 }
	}
	source := os.args[2]
	mtime := os.file_last_mod_unix(source) + 7
	os.utime(source, mtime, mtime) or { panic(err) }
	live_reload_check()
	assert attempts() == 11
	assert live_failures == 1
	assert live_code_pages.len == 1
	live_page_free(live_code_pages[0])
}
')!
		result := os.exec([@VEXE, '-enable-globals', 'run', program, root, source])
		assert result.exit_code == 0, result.output
		assert result.output.count('waiting for the next change') == 1
		assert os.read_lines(os.join_path(root, 'attempts'))!.len == 11
	}
}

fn test_v_string_literal_escapes_all_control_bytes() {
	assert v_v_string_literal('a\x00b\x01c\x1fd\x7fe\tf\rg') == r'"a\x00b\x01c\x1fd\x7fe\tf\rg"'
	assert v_v_string_literal('quote " slash \\ dollar $') == r'"quote \" slash \\ dollar \$"'
}

module driver

import os
import v.parser
import v.pref

// Exercise the generated reload loop without executing any replacement code.
// A fake compiler succeeds on attempt five, then fails five more times.
fn test_live_reload_retries_and_disables_after_consecutive_failures() {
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
echo try >> "$VTMP/attempts"
test "$(wc -l < "$VTMP/attempts")" -eq 5 || exit 1
test "$#" -eq 6
test "$4" = "-o"
test "$(dirname "$5")" = "$VTMP"
printf data > "$5"
')!
		generated := v3_live_reload_source(a, source, '/bin/sh', [script])
		assert generated.len > 0
		program := os.join_path(root, 'probe.c.v')
		os.write_file(program, generated + '
fn counter() int { return 1 }
fn live_page_alloc() voidptr { return unsafe { malloc(4) } }
fn live_page_failed(p voidptr) bool { return p == unsafe { nil } }
fn live_page_free(p voidptr) { unsafe { free(p) } }
fn live_page_protect_rx(p voidptr) bool { return p != unsafe { nil } }
fn live_page_flush(p voidptr, size uint) { assert size == 4 }
fn main() {
	os.setenv("VTMP", os.args[1], true)
	for attempt in 1 .. 12 {
		live_mtime = 0
		live_reload_check()
		assert live_disabled == (attempt >= 10)
		if attempt == 5 {
			assert live_failures == 0
			assert live_code_pages.len == 1
		}
	}
	live_page_free(live_code_pages[0])
}
')!
		result := os.exec([@VEXE, '-enable-globals', 'run', program, root])
		assert result.exit_code == 0, result.output
		assert result.output.count('disabling hot reload') == 1
		attempts := os.read_lines(os.join_path(root, 'attempts'))!
		assert attempts.len == 10
	}
}

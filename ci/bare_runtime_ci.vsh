// bare_runtime_ci.vsh runs the bare/freestanding runtime tests of the current host.
//
// The test files gate themselves per platform, so one script serves Linux, the
// BSDs and macOS: on a host a file does not support, its tests return early. A
// file that skips is still compiled, and a build or runtime failure fails the job.
//
// Optional arguments filter the file names, like VTEST_ONLY:
//   v run ci/bare_runtime_ci.vsh vlibc_linux freestanding_tls
import os

const test_roots = ['vlib/v/tests', 'vlib/v/compiler_tests']

const name_fragments = ['vlibc_', 'freestanding_', 'syscalls_', 'bare_']

fn main() {
	filters := os.args[1..]
	mut files := []string{}
	for root in test_roots {
		names := os.ls(root) or { continue }
		for name in names {
			if !name.ends_with('_test.v') {
				continue
			}
			if !name_fragments.any(name.contains(it)) {
				continue
			}
			if filters.len > 0 && !filters.any(name.contains(it)) {
				continue
			}
			files << os.join_path(root, name)
		}
	}
	files.sort()
	if files.len == 0 {
		eprintln('bare_runtime_ci: no test files matched')
		exit(1)
	}
	mut failed := []string{}
	for file in files {
		println('=== ${file}')
		result := os.exec([@VEXE, '-silent', 'test', file])
		if result.exit_code != 0 {
			println(result.output)
			failed << file
		}
	}
	if failed.len > 0 {
		eprintln('bare_runtime_ci: ${failed.len} of ${files.len} test files failed:')
		for file in failed {
			eprintln('  ${file}')
		}
		exit(1)
	}
	println('bare_runtime_ci: all ${files.len} test files passed')
}

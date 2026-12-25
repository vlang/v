module vtest

import os
import v.cmdexec

// compiler_is_optimized reports whether `compiler` was built with -prod: only such a compiler
// accepts a project that has `require_vprod: true`. The project is written to `workdir`. Tests
// that compile the whole compiler with one of their own can use an optimized @VEXE instead. Like
// every build of the compiler, it uses the prealloc arena, unless TinyCC compiled it.
pub fn compiler_is_optimized(compiler string, workdir string) bool {
	project := os.join_path(workdir, 'needs_vprod')
	source := os.join_path(project, 'main.v')
	os.mkdir_all(project) or { return false }
	os.write_file(os.join_path(project, 'v.mod'), 'Module { require_vprod: true }\n') or { return false }
	os.write_file(source, 'fn main() {}\n') or { return false }
	return cmdexec.run(compiler, ['-check', source]).exit_code == 0
}

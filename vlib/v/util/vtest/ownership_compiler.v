module vtest

import os
import v.cmdexec

// build_ownership_compiler builds a private ownership-enabled driver in workdir.
// Emit a C project so the frontend can exit before the C compiler starts.
pub fn build_ownership_compiler(compiler string, workdir string, cc string) !string {
	project := os.join_path(os.real_path(workdir), 'compiler')
	vlib := os.join_path(@VEXEROOT, 'vlib')
	generate := os.exec([compiler, '-cc', cc, '-gc', 'none', '-d', 'ownership', '-path', vlib,
		'-generate-c-project', project, os.join_path(vlib, 'v', 'v.v')])
	if generate.exit_code != 0 {
		return error(generate.output)
	}
	build := $if windows {
		cmdexec.run_in_merged('cmd', ['/c', 'build.bat'], project)
	} $else {
		cmdexec.run_in_merged('sh', [os.join_path(project, 'build.sh')], project)
	}
	if build.exit_code != 0 {
		return error(build.output)
	}
	binary := os.join_path(project, 'v')
	return if os.is_file(binary) { binary } else { binary + '.exe' }
}

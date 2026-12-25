module vtest

import os
import v.cmdexec

// build_ownership_compiler returns an ownership-enabled driver: the one that the
// test session shares (V3_TEST_UNIT_SHARED_V3_OWNERSHIP) when it was built from
// these sources, or else a private one built in workdir, once. Building one takes
// minutes on a Windows runner, which two builds of one test program ran past the
// 300 s limit of. The private build emits a C project, so that the frontend can
// exit before the C compiler starts.
pub fn build_ownership_compiler(compiler string, workdir string, cc string) !string {
	if shared := shared_ownership_compiler() {
		return shared
	}
	project := os.join_path(os.real_path(workdir), 'compiler')
	built := os.join_path(project, 'v')
	for existing in [built, built + '.exe'] {
		if os.is_file(existing) && os.is_executable(existing) {
			return existing
		}
	}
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

// shared_ownership_compiler returns the ownership compiler that `v test` prepared for
// the session, when it was built from the V3 sources of this checkout.
fn shared_ownership_compiler() ?string {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	if shared == '' || !os.is_file(shared) || !os.is_executable(shared) {
		return none
	}
	v_src := os.join_path(@VEXEROOT, 'vlib', 'v', 'v.v')
	if os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) != os.real_path(v_src) {
		return none
	}
	return os.real_path(shared)
}

// windows_job_repeats_the_gcc_job reports whether the test runs in a CI job for another C compiler
// than GCC on Windows. A test that uses the MinGW gcc in every Windows job, whatever compiler
// the job is for, does the same work in each. If that work takes minutes, such as building an
// ownership compiler, leave it to the `gcc-windows-self-tests` job.
pub fn windows_job_repeats_the_gcc_job() bool {
	return os.getenv('GITHUB_JOB') in ['msvc-windows-self-tests', 'tcc-windows']
}

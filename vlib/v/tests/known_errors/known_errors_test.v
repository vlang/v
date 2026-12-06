import os
import v.cmdexec

const vexe = @VEXE

const vroot = @VMODROOT

const testdata_folder = os.join_path(@DIR, 'testdata')

fn test_known_errors_testdata_folder_exists() {
	assert os.is_dir(testdata_folder)
}

fn test_known_failures_are_still_failures() {
	assert os.is_dir(testdata_folder), testdata_folder
	mut oks := []string{}
	mut files := os.walk_ext(testdata_folder, '.v')
	files << os.walk_ext(testdata_folder, '.vv')
	mut flags := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// Match the shard's GC mode and libc for the fixture builds.
			flags << ['-gc', 'none', '-glibc']
		}
	}
	for f in files {
		args := [...flags, f]
		cmd := [vexe, ...args].map(os.quoted_path(it)).join(' ')
		println('known compilation failure: ${cmd}')
		res := cmdexec.run_in_merged(vexe, args, vroot)
		if res.exit_code == 0 {
			oks << cmd
			println('    unexpectedly COMPILED: ${cmd}')
		} else {
			assert true
		}
	}
	println('Summary: ${files.len} files, ${oks.len} unexpectedly succeeded.')
	if oks.len != 0 {
		for cmd in oks {
			println('    expected to fail, but SUCCEEDED command: ${cmd}')
		}
		assert false
	}
}

import os

const issue_27584_vexe = os.quoted_path(@VEXE)

fn test_importing_gg_checks_cleanly_on_linux() {
	$if !linux {
		return
	}
	source_path := os.join_path(os.vtmp_dir(), 'issue_27584_import_gg_${os.getpid()}.v')
	defer {
		os.rm(source_path) or {}
	}
	os.write_file(source_path, 'module main

import gg as _

fn main() {}
') or { panic(err) }
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			args << '-glibc'
		}
	}
	args << ['-os', 'linux', '-check', source_path]
	res := os.exec(args)
	assert res.exit_code == 0, res.output
}

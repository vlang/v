import os

fn test_package_install_and_audit_examples() {
	// Reuse VPM's isolated repository fixtures and local advisory data.
	for suite, name in {
		'parse':         'test_repository_names_ignore_trailing_slashes'
		'install_local': 'test_install_continues_after_refusing_local_git_changes,test_reinstall_preserves_local_mercurial_work'
		'audit':         'test_audit_reports_modules_without_a_known_version'
	} {
		path := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vpm', '${suite}_test.v')
		result := os.exec([@VEXE, '-silent', path, '-run-only', name])
		assert result.exit_code == 0, result.output
	}
}

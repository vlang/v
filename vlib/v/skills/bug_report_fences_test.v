import os

fn test_bug_report_markdown_fences() {
	// Exercise the report builder without opening a browser or submitting an issue.
	path := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vbugreport', 'report_test.v')
	result := os.exec([@VEXE, '-silent', path, '-run-only',
		'test_fenced_block_keeps_embedded_markdown_inside_the_report'])
	assert result.exit_code == 0, result.output
}

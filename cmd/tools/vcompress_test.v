import os

fn test_compress_reports_unsupported_type() {
	result := os.exec([@VEXE, 'compress', 'unknown-format', 'input.txt', 'output.z'])
	assert result.exit_code != 0
	assert result.output.trim_space().ends_with('unsupported type: unknown-format'), result.output
}

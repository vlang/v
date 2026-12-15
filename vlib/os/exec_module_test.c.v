module os

fn test_capture_from_inside_module_os() {
	direct := exec([@VEXE, 'version'])
	assert direct.exit_code == 0, direct.output
	assert direct.output.starts_with('V '), direct.output
}

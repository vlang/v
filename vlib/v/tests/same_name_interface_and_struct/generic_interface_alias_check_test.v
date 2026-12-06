import os

// These regressions exercise type checking of generic interfaces from other modules.
fn test_generic_interface_aliases_resolve_in_the_declaring_file() {
	project := os.join_path(@DIR, 'generic_interface_alias_cross_file_project')
	res := os.exec([@VEXE, '-check', project])
	assert res.exit_code == 0, res.output
}

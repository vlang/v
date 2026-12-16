import os

fn test_vshader_passes_ownership_check() {
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vshader.v')
	res := os.exec([@VEXE, '-gc', 'none', '-ownership', '-check', source])
	assert res.exit_code == 0, res.output
}

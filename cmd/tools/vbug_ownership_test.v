import os

fn test_vbug_passes_ownership_check() {
	source := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vbug.v')
	res := os.exec([@VEXE, '-gc', 'none', '-ownership', '-check', source])
	assert res.exit_code == 0, res.output
}

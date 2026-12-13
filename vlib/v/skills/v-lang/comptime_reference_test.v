import os
import v.cmdexec

fn test_comptime_reference_examples() {
	path := os.join_path(@VEXEROOT, 'vlib', 'v', 'skills', 'v-lang', 'references', 'COMPTIME.md')
	result := cmdexec.run_with_timeout(@VEXE, ['check-md', path], 180_000)
	assert result.exit_code == 0, result.output
}

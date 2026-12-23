import os
import v.cmdexec

fn test_comptime_reference_examples() {
	path := os.join_path(@VEXEROOT, 'vlib', 'v', 'skills', 'v-lang', 'references', 'COMPTIME.md')
	// Avoid optimizing check-md and the formatter it launches for these examples.
	result, _ := cmdexec.run_merged_timed_with_env(@VEXE, ['check-md', path], 180_000, {
		'VFLAGS': (os.getenv('VFLAGS') + ' -no-prod-options').trim_space()
	}, true)
	assert result.exit_code == 0, result.output
}

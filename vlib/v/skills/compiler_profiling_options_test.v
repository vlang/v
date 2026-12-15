import os

// The v-tools skill recommends these options on the existing compiler, without a tracev build.
fn test_compiler_stage_profiling_options() {
	root := os.join_path(os.vtmp_dir(), 'skill_compiler_profiling_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("profile") }')!
	for flag in ['-v', '-show-timings', '-show-instructions'] {
		output := os.join_path(root, '${flag}.c')
		result := os.exec([@VEXE, flag, '-gc', 'none', '-nocache', '-o', output, source])
		assert result.exit_code == 0, result.output
		assert os.is_file(output)
		for stage in ['parse .v', 'check', 'cgen', 'total'] {
			assert result.output.contains(stage), result.output
		}
		assert result.output.contains(' ms'), result.output
		if flag == '-v' {
			assert result.output.contains('parsed .v lines'), result.output
		}
		$if macos {
			if flag == '-show-instructions' {
				assert result.output.contains('G instructions')
					|| result.output.contains('instruction counts are unavailable'), result.output
			}
		}
	}
}

fn test_tracev_skill_note_reports_retirement() {
	result := os.exec([@VEXE, 'tracev'])
	assert result.exit_code == 1, result.output
	assert result.output.contains('`v tracev` is retired'), result.output
}

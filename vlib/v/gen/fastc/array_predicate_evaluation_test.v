module fastc

import os
import v.cmdexec

fn test_fastc_array_predicate_evaluation_order() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_predicate_order_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn matches(n int) bool {
	println(n)
	return n == 1
}

fn main() {
	found := [1, 9].any(matches(it))
	println(found)
	println([0, 8].all(matches(it)))
}
')!
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-gc', 'none', 'run', source], root, {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().split_into_lines() == ['1', '9', 'true', '0', '8', 'false']
}

module main

import os
import v.cmdexec

fn test_repeated_function_defer_registration_order() ! {
	$if !linux && !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'repeated_function_defer_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn repeated(n int) {
	for _ in 0 .. n {
		defer(fn) { println('a') }
		defer(fn) { println('b') }
	}
	println('end')
}
fn main() {
	repeated(0)
	repeated(2)
}
")!
	mut backends := ['fastc']
	$if arm64 {
		backends << 'arm64'
	}
	for backend in backends {
		res := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-gc', 'none', 'run', source], root, {
			'VEXE':                   @VEXE
			'VFLAGS':                 ''
			'VOSARGS':                ''
			'V_MACOS_V3_NO_FALLBACK': '1'
		})
		assert res.exit_code == 0, res.output
		assert res.output.trim_space().split_into_lines() == ['end', 'end', 'b', 'b', 'a', 'a'], backend
	}
}

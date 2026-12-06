module amd64

import os
import v.util.vtest.native_fixture

$if linux && amd64 {
	import v.parser
	import v.pref
	import v.ssa
	import v.transform
	import v.types
}

fn test_native_capturing_closures_preserve_context_and_call_abi() {
	$if !linux || !amd64 {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'amd64_closure_${os.getpid()}.v')
	output := path.all_before_last('.')
	test_compiler := output + '_compiler'
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
		os.rm(test_compiler) or {}
	}
	os.write_file(path, 'module main
struct CaptureResult {
    total int
    label string
}
fn make_callback(offset int, label string) fn (int) CaptureResult {
    return fn [offset, label] (value int) CaptureResult {
        return CaptureResult{offset + value, label}
    }
}
fn main() {
    first := make_callback(7, "first")
    second := make_callback(11, "second")
    a := first(5)
    b := second(2)
    assert a.total == 12 && a.label == "first"
    assert b.total == 13 && b.label == "second"
    assert first(1).total == 8
    job := spawn first(3)
    c := job.wait()
    assert c.total == 10 && c.label == "first"
    scale := 2.5
    multiply := fn [scale] (value f64) f64 { return scale * value }
    assert multiply(4.0) == 10.0
}
')!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	compiled := native_fixture.run('amd64', compiler, test_compiler, [compiler, '-gc', 'none',
		'-b', 'amd64', '-o', output, path])
	assert compiled.exit_code == 0, compiled.output
	assert os.exists(output), compiled.output
	result := os.exec([output])
	assert result.exit_code == 0, result.output
}

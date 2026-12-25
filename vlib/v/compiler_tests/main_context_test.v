import os
import v.tempname

fn run_main_source(source string) (int, string) {
	dir := os.join_path(os.vtmp_dir(), 'v_main_context_${tempname.unique_token()}')
	os.mkdir(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	res := os.exec([@VEXE, 'run', file])
	return res.exit_code, res.output
}

fn test_main_observes_the_implicit_context() {
	exit_code, output := run_main_source('fn main(ctx ImplicitContext) {
	assert ctx.allocator.handle == unsafe { nil }
	println("ok")
}
')
	assert exit_code == 0, output
	assert output.contains('ok'), output
}

fn test_main_still_rejects_ordinary_arguments() {
	exit_code, output := run_main_source('fn main(x int) {
	println(x)
}
')
	assert exit_code != 0, output
	assert output.contains('cannot have arguments'), output
}

import os

fn test_main_math_function_names_with_optimizing_c_compilers() {
	dir := os.join_path(os.vtmp_dir(), 'math_function_names_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	compilers := $if windows { ['gcc'] } $else { ['gcc', 'clang'] }
	for compiler in compilers {
		cc := os.find_abs_path_of_executable(compiler) or { continue }
		for name, source in {
			'numeric': 'fn sin(x f64) f64 { return x + 0.5 }
fn exp(x f64) f64 { return x + 1.5 }
fn tan(x f64) f64 { return x + 2.5 }
fn atan(x f64) f64 { return x + 3.5 }
fn exp2(x f64) f64 { return x + 4.5 }
fn log2(x f64) f64 { return x + 5.5 }
fn cbrt(x f64) f64 { return x + 6.5 }
fn trunc(x f64) f64 { return x + 7.5 }
fn sinf(x f32) f32 { return x + 8.5 }
fn main() {
	assert sin(1.0) == 1.5
	assert exp(1.0) == 2.5
	assert tan(1.0) == 3.5
	assert atan(1.0) == 4.5
	assert exp2(1.0) == 5.5
	assert log2(1.0) == 6.5
	assert cbrt(1.0) == 7.5
	assert trunc(1.0) == 8.5
	assert sinf(1.0) == 9.5
	println("ok")
}
'
			'header':  '#include <math.h>
fn trunc(s string, n int) string { return s[..n] }
fn exp2(s string) string { return s }
fn nexttowardf(s string) string { return s }
fn main() {
	assert trunc("hello world", 5) == "hello"
	assert exp2("custom exp2") == "custom exp2"
	assert nexttowardf("custom nexttowardf") == "custom nexttowardf"
	println("ok")
}
'
		} {
			input := os.join_path(dir, '${name}.c.v')
			binary := os.join_path(dir, '${name}_${compiler}' + $if windows { '.exe' } $else { '' })
			os.write_file(input, source)!
			compiled := os.exec([@VEXE, '-nocache', '-gc', 'none', '-cc', cc, '-cflags', '-O2',
				'-o', binary, input])
			assert compiled.exit_code == 0, '${compiler} ${name}: ${compiled.output}'
			ran := os.exec([binary])
			assert ran.exit_code == 0, '${compiler} ${name}: ${ran.output}'
			assert ran.output.trim_space() == 'ok', ran.output
		}
	}
}

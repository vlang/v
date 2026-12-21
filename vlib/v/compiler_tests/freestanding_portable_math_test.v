import os

// Generate the BSD fallback on Linux, then link only its pure math
// functions. No target startup code or system calls enter the host test.
fn test_freestanding_portable_math_special_values() ! {
	$if !linux || !amd64 {
		return
	}
	gcc := os.find_abs_path_of_executable('gcc') or { return }
	root := os.join_path(os.vtmp_dir(), 'v_bare_math_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	generated := os.join_path(root, 'main.c')
	obj := os.join_path(root, 'math.o')
	client := os.join_path(root, 'check.c')
	binary := os.join_path(root, 'check')
	os.write_file(src, 'fn main() {}\n')!
	os.write_file(client, portable_math_client)!
	build := os.exec([@VEXE, '-os', 'freebsd', '-arch', 'amd64', '-freestanding', '-gc', 'none',
		'-d', 'v_bare_no_startup', '-cc', 'gcc', '-o', generated, src])
	assert build.exit_code == 0, build.output
	compile := os.exec([gcc, '-ffreestanding', '-Werror=div-by-zero', '-fno-stack-protector',
		'-ffunction-sections', '-fdata-sections', '-nostdlib', '-r',
		'-Wl,--gc-sections,-u,bf_pow,-u,bf_fabs,-u,bf_exp,-u,bf_ln', '-o', obj, generated])
	assert compile.exit_code == 0, compile.output
	link := os.exec([gcc, '-o', binary, client, obj])
	assert link.exit_code == 0, link.output
	run := os.exec([binary])
	assert run.exit_code == 0, 'portable math case ${run.exit_code}: ${run.output}'
}

const portable_math_client = '
typedef unsigned long long Bits;
typedef union { double x; Bits bits; } Value;
double bf_pow(double, double);
double bf_fabs(double);
double bf_ln(double);
double bf_exp(double);

int main(void) {
    const Bits inf = 0x7ff0000000000000ULL;
    const Bits sign = 1ULL << 63;
    const Value negative_nan = { .bits = 0xfff8000000000042ULL };
    if ((Value){.x = bf_fabs(-0.0)}.bits != 0) return 1;
    if ((Value){.x = bf_fabs(negative_nan.x)}.bits != (negative_nan.bits & ~sign)) return 2;
    if ((Value){.x = bf_pow(0.0, -3.0)}.bits != inf) return 3;
    if (!__builtin_isnan(bf_pow(-2.0, 0.5))) return 4;
    if (!__builtin_isnan(bf_pow(negative_nan.x, 3.0))) return 5;
    if (!__builtin_isnan(bf_ln(-1.0))) return 6;
    if ((Value){.x = bf_ln(0.0)}.bits != (sign | inf)) return 7;
    if ((Value){.x = bf_exp(720.0)}.bits != inf) return 8;
    if (bf_pow(-2.0, 3.0) != -8.0) return 9;
    return 0;
}
'

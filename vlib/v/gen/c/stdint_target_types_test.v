module c

import os
import v.cmdexec

fn stdint_target_test_compilers() []string {
	mut compilers := []string{}
	for name in ['cc', 'clang'] {
		if compiler := os.find_abs_path_of_executable(name) {
			path := os.real_path(compiler)
			if path !in compilers {
				compilers << path
			}
		}
	}
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if os.is_file(tcc) {
		compilers << tcc
	}
	return compilers
}

fn stdint_target_constant_checks() string {
	return '
_Static_assert(sizeof(int64_t) == 8, "int64_t width");
_Static_assert(sizeof(uint64_t) == 8, "uint64_t width");
_Static_assert(sizeof(intmax_t) >= 8, "intmax_t width");
_Static_assert(sizeof(uintmax_t) >= 8, "uintmax_t width");
_Static_assert(_Generic(INT64_C(0), int64_t: 1, default: 0), "INT64_C type");
_Static_assert(_Generic(UINT64_C(0), uint64_t: 1, default: 0), "UINT64_C type");
_Static_assert(_Generic(INT64_MIN, int64_t: 1, default: 0), "INT64_MIN type");
_Static_assert(_Generic(INT64_MAX, int64_t: 1, default: 0), "INT64_MAX type");
_Static_assert(_Generic(UINT64_MAX, uint64_t: 1, default: 0), "UINT64_MAX type");
_Static_assert(_Generic(INTMAX_MAX, intmax_t: 1, default: 0), "INTMAX_MAX type");
_Static_assert(_Generic(UINTMAX_MAX, uintmax_t: 1, default: 0), "UINTMAX_MAX type");
/* These controls reject casts and exercise the full decimal literal range. */
#if INT64_C(9223372036854775807) != 9223372036854775807LL
#error INT64_C value
#endif
#if UINT64_C(18446744073709551615) != 18446744073709551615ULL
#error UINT64_C value
#endif
#if INT64_MAX != 9223372036854775807LL || INT64_MIN != (-9223372036854775807LL - 1)
#error int64_t limits
#endif
#if UINT64_MAX != UINT64_C(18446744073709551615)
#error uint64_t limit
#endif
#if INTMAX_MAX < INT64_MAX || UINTMAX_MAX < UINT64_MAX
#error maximum integer limits
#endif
int main(void) { return 0; }
'
}

fn check_stdint_target_source(name string, prefix string) ! {
	dir := os.join_path(os.vtmp_dir(), 'stdint_${name}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, '${name}.c')
	os.write_file(source, prefix + c_stdint_header_text() + stdint_target_constant_checks())!
	for i, compiler in stdint_target_test_compilers() {
		result := cmdexec.run(compiler, ['-std=c11', '-Werror', '-c', source, '-o',
			os.join_path(dir, '${name}_${i}.o')])
		assert result.exit_code == 0, '${compiler}: ${result.output}'
	}
}

fn test_headerless_stdint_matches_preincluded_compiler_integer_types() ! {
	$if windows {
		return
	}
	// Cosmopolitan's forced preinclude declares these types without a stdint
	// header guard. On LP64 targets the compiler spells them as long, not long long.
	preinclude := '#ifdef __INT64_TYPE__
typedef __INT64_TYPE__ int64_t;
#endif
#ifdef __UINT64_TYPE__
typedef __UINT64_TYPE__ uint64_t;
#endif
#ifdef __INTMAX_TYPE__
typedef __INTMAX_TYPE__ intmax_t;
#endif
#ifdef __UINTMAX_TYPE__
typedef __UINTMAX_TYPE__ uintmax_t;
#endif
'
	check_stdint_target_source('preincluded', preinclude)!
}

fn test_headerless_stdint_retains_fallback_without_compiler_type_macros() ! {
	$if windows {
		return
	}
	// Keep the compiler constant macros defined: without its type macros, the
	// typedefs and constants must both use the fallback rather than mixing types.
	check_stdint_target_source('fallback', '#undef __INT64_TYPE__
#undef __UINT64_TYPE__
#undef __INTMAX_TYPE__
#undef __UINTMAX_TYPE__
')!
}

fn test_headerless_stdint_accepts_compiler_literal_suffix_macros() ! {
	$if windows {
		return
	}
	// Clang supplies suffix macros instead of GCC's function-like macros.
	// Exercise that interface even on hosts where Clang is not installed.
	check_stdint_target_source('suffix', '#undef __INT64_TYPE__
#define __INT64_TYPE__ long long
#undef __UINT64_TYPE__
#define __UINT64_TYPE__ unsigned long long
#undef __INT64_C
#undef __UINT64_C
#undef __INT64_C_SUFFIX__
#define __INT64_C_SUFFIX__ LL
#undef __UINT64_C_SUFFIX__
#define __UINT64_C_SUFFIX__ ULL
')!
}

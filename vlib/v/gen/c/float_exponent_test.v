module c

import os
import v.cmdexec
import v.flat
import v.pref
import v.types

fn test_float_precision_normalizes_padded_crt_exponents() {
	cc := os.find_abs_path_of_executable('cc') or { return }
	dir := os.join_path(os.vtmp_dir(), 'float_exponent_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	mut g := FlatGen.new()
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	g.a = &ast
	g.tc = &tc
	g.has_builtins = true
	g.builtin_abi_decls()
	helpers := g.sb.str().split_into_lines().filter(it.starts_with('static inline string v_f64_exp(')
		|| it.starts_with('static inline string v_f64_general(')
		|| it.starts_with('static inline string v_f64_nonfinite(')
		|| it.starts_with('static inline int v_f64_snprintf(')
		|| it.starts_with('static inline string v_f64_printf(')
		|| it.starts_with('static inline int v_float_normalize_exponent(')).join('\n')
	// Inject the Windows CRT exponent padding into the actual generated helpers.
	// Precision 200 also exercises their dynamically allocated snprintf buffer.
	prefix := '
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>
#include <stddef.h>
#include <assert.h>
#include <math.h>
typedef unsigned char u8;
typedef struct { u8* str; int len; int is_lit; } string;
static u8* malloc_noscan(ptrdiff_t n) { return malloc((size_t)n); }
static string v_c_lit(const char* s, int n) { return (string){(u8*)s, n, 1}; }
/* Like the msvcrt of TinyCC on Windows: -1 instead of the needed length. */
static int truncation_returns_minus_one = 0;
static int padded_snprintf(char* out, size_t cap, const char* format, ...) {
    char text[4096];
    va_list args;
    va_start(args, format);
    int n = vsnprintf(text, sizeof(text), format, args);
    va_end(args);
    assert(n >= 0 && n + 2 < (int)sizeof(text));
    int first = n;
    while (first > 0 && text[first - 1] >= 48 && text[first - 1] <= 57) --first;
    if (first >= 2 && (text[first - 2] == 101 || text[first - 2] == 69)
        && (text[first - 1] == 43 || text[first - 1] == 45) && n - first == 2) {
        memmove(text + first + 1, text + first, (size_t)(n - first + 1));
        text[first] = 48;
        ++n;
    }
    if (cap > 0) {
        size_t copied = (size_t)n < cap - 1 ? (size_t)n : cap - 1;
        memcpy(out, text, copied);
        out[copied] = 0;
    }
    if (truncation_returns_minus_one && (size_t)n >= cap) return -1;
    return n;
}
#undef snprintf
#define snprintf padded_snprintf
'
	checks := '
#undef snprintf
int main(void) {
    double values[] = {1.23456789e13, -1.23456789e13, 2.0, 1e-9, 1e99,
        1e100, 1e-100, 1e308, 1e-308};
    int precisions[] = {0, 2, 200};
    for (truncation_returns_minus_one = 0; truncation_returns_minus_one < 2; ++truncation_returns_minus_one)
    for (size_t v = 0; v < sizeof(values)/sizeof(values[0]); ++v)
        for (size_t p = 0; p < sizeof(precisions)/sizeof(precisions[0]); ++p)
            for (int upper = 0; upper < 2; ++upper)
                for (int general = 0; general < 2; ++general) {
                    char expected[4096];
                    const char* format = general ? (upper ? "%.*G" : "%.*g")
                        : (upper ? "%.*E" : "%.*e");
                    int n = snprintf(expected, sizeof(expected), format, precisions[p], values[v]);
                    /* Rebuild the integer exponent independently of CRT float padding. */
                    char* exponent = strrchr(expected, upper ? 69 : 101);
                    if (exponent != NULL) {
                        int power = (int)strtol(exponent + 1, NULL, 10);
                        size_t offset = (size_t)(exponent - expected);
                        int digits = snprintf(exponent, sizeof(expected) - offset, "%c%+03d",
                            upper ? 69 : 101, power);
                        assert(digits > 0);
                        n = (int)offset + digits;
                    }
                    string actual = general ? v_f64_general(values[v], precisions[p], upper)
                        : v_f64_exp(values[v], precisions[p], upper);
                    assert(actual.len == n);
                    assert(strcmp((char*)actual.str, expected) == 0);
                    assert(actual.str[actual.len] == 0);
                    free(actual.str);
                }
    /* Every C library spells non-finite values differently; V spells them itself. */
    const char* spelled[] = {"nan", "-nan", "inf", "-inf"};
    double special[] = {NAN, -NAN, INFINITY, -INFINITY};
    for (int i = 0; i < 4; ++i)
        for (int upper = 0; upper < 2; ++upper) {
            string e = v_f64_exp(special[i], 2, upper);
            string g = v_f64_general(special[i], 200, upper);
            char expected[8];
            for (int c = 0; spelled[i][c] != 0 || (expected[c] = 0); ++c)
                expected[c] = upper && spelled[i][c] >= 97 ? (char)(spelled[i][c] - 32) : spelled[i][c];
            assert(strcmp((char*)e.str, expected) == 0 && e.len == (int)strlen(expected));
            assert(strcmp((char*)g.str, expected) == 0 && g.len == (int)strlen(expected));
        }
    return 0;
}
'
	source := os.join_path(dir, 'exponents.c')
	binary := os.join_path(dir, 'exponents' + $if windows { '.exe' } $else { '' })
	os.write_file(source, prefix + helpers + checks)!
	compiled := cmdexec.run(cc, ['-std=c99', '-Wall', '-Wextra', '-Werror', '-o', binary, source])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(binary, [])
	assert executed.exit_code == 0, executed.output
}

fn test_windows_tcc_float_printf_is_correctly_rounded() {
	// The check compares the helpers against the host printf, and on Windows that
	// is the msvcrt one the helpers replace (MinGW `cc` links it too).
	$if windows {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	dir := os.join_path(os.vtmp_dir(), 'float_exact_printf_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	mut g := FlatGen.new()
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	g.a = &ast
	g.tc = &tc
	g.has_builtins = true
	g.target = pref.Target{
		os: 'windows'
	}
	g.set_ccompiler('tcc')
	g.builtin_abi_decls()
	generated := g.sb.str()
	start := generated.index('static inline int v_float_normalize_exponent(') or {
		assert false, 'missing float exponent helpers'
		return
	}
	end_marker := 'static inline string v_f64_general('
	end := generated.index_after(end_marker, start) or {
		assert false, 'missing v_f64_general'
		return
	}
	// Fixed and scientific formatting share the digit generator, emitted before both.
	assert generated[..start].contains(float_exact_digits_helper)
	line_end := generated.index_after('\n', end) or { generated.len }
	helpers := float_exact_digits_helper + generated[start..line_end]
	// msvcrt prints these differently: it rounds ties away from zero and stops after
	// 17 significant digits. The host C library (glibc, macOS) is correctly rounded.
	assert !helpers.contains('snprintf(out, size, "%.*')
	prefix := '
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stddef.h>
#include <assert.h>
#include <math.h>
typedef unsigned char u8;
typedef unsigned int u32;
typedef unsigned long long u64;
typedef struct { u8* str; int len; int is_lit; } string;
static u8* malloc_noscan(ptrdiff_t n) { return malloc((size_t)n); }
static string v_c_lit(const char* s, int n) { return (string){(u8*)s, n, 1}; }
'
	checks := '
static void expect(string actual, const char* expected) {
    if (strcmp((char*)actual.str, expected) != 0 || actual.len != (int)strlen(expected)) {
        printf("got %s, want %s\\n", (char*)actual.str, expected);
        exit(1);
    }
}
int main(void) {
    expect(v_f64_exp(1.25, 1, 0), "1.2e+00");
    expect(v_f64_exp(-1.25, 1, 1), "-1.2E+00");
    expect(v_f64_exp(1.75, 1, 0), "1.8e+00");
    expect(v_f64_exp(2.5, 0, 0), "2e+00");
    expect(v_f64_exp(0.125, 1, 0), "1.2e-01");
    expect(v_f64_exp(9.95, 1, 0), "9.9e+00");
    expect(v_f64_exp(99.5, 1, 0), "1.0e+02");
    expect(v_f64_exp(0.1, 20, 0), "1.00000000000000005551e-01");
    expect(v_f64_exp(-0.0, 2, 0), "-0.00e+00");
    expect(v_f64_exp(1e300, 0, 0), "1e+300");
    expect(v_f64_general(1.25, 2, 0), "1.2");
    expect(v_f64_general(99.5, 2, 0), "1e+02");
    expect(v_f64_general(0.0001234, 2, 0), "0.00012");
    expect(v_f64_general(-0.0, 0, 0), "-0");
    double values[] = {0.0, -0.0, 1.25, -1.25, 2.5, 0.125, 9.95, 99.5, 0.1, 0.15, 1.35,
        2.675, 123456.0, 999999.5, 1e15, 1e16, 1e17, 1e21, 1e22, 1e23, 1e-5, 1e-4,
        1.5e-4, 1e-10, 1e-307, 1e308, 1.7976931348623157e308, 2.2250738585072014e-308,
        4.9406564584124654e-324, 1e-320, 3.0 / 7.0, -2.0 / 3.0, 5e-324 * 12345};
    char expected[2048];
    char actual[2048];
    for (size_t v = 0; v < sizeof(values) / sizeof(values[0]); ++v)
        for (int p = 0; p <= 800; p = p < 24 ? p + 1 : p * 2)
            for (int upper = 0; upper < 2; ++upper)
                for (int general = 0; general < 2; ++general) {
                    const char* format = general ? (upper ? "%.*G" : "%.*g")
                        : (upper ? "%.*E" : "%.*e");
                    int n = snprintf(expected, sizeof(expected), format, p, values[v]);
                    int m = v_f64_snprintf(actual, sizeof(actual), values[v], p, upper, general);
                    if (n != m || strcmp(expected, actual) != 0) {
                        printf("%s with precision %d: got %s, want %s\\n", format, p, actual, expected);
                        return 1;
                    }
                    /* snprintf semantics: the needed length and a terminated prefix. */
                    char small[5] = {1, 1, 1, 1, 1};
                    assert(v_f64_snprintf(small, sizeof(small), values[v], p, upper, general) == n);
                    assert(strncmp(small, expected, 4) == 0 && small[n < 4 ? n : 4] == 0);
                }
    return 0;
}
'
	source := os.join_path(dir, 'exact.c')
	binary := os.join_path(dir, 'exact' + $if windows { '.exe' } $else { '' })
	os.write_file(source, prefix + helpers + checks)!
	compiled := cmdexec.run(cc, ['-std=c99', '-Wall', '-Wextra', '-Werror', '-o', binary, source])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(binary, [])
	assert executed.exit_code == 0, executed.output
}

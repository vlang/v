// Checks the 128-bit division helpers in thirdparty/builtins/compiler_builtins.c
// against an independent reference. The helpers are renamed so the
// host's libgcc/compiler-rt versions do not get used instead.
#include <stdio.h>

#define __udivti3 v_test_udivti3
#define __umodti3 v_test_umodti3
#define __udivmodti4 v_test_udivmodti4
#include BUILTINS_SOURCE

#ifndef __SIZEOF_INT128__
int main(void) {
	puts("skip: no __int128");
	return 0;
}
#else

typedef unsigned __int128 u128;
typedef unsigned long long u64;

static int failures = 0;

static void check(u128 a, u128 b) {
	u128 r = 0;
	u128 q = v_test_udivmodti4(a, b, &r);
#if defined(_WIN32) && defined(_MSC_VER)
	// Clang targeting MSVC accepts __int128 but the CRT lacks its division helpers.
	u128 expected_q = 0, expected_r = 0;
	for (int bit = 127; bit >= 0; --bit) {
		expected_r = (expected_r << 1) | ((a >> bit) & 1);
		if (expected_r >= b) {
			expected_r -= b;
			expected_q |= (u128)1 << bit;
		}
	}
#else
	u128 expected_q = a / b, expected_r = a % b;
#endif
	if (q == expected_q && r == expected_r && v_test_udivti3(a, b) == expected_q &&
		v_test_umodti3(a, b) == expected_r) {
		return;
	}
	if (failures < 10) {
		printf("wrong result for %016llx%016llx / %016llx%016llx\n", (u64)(a >> 64), (u64)a,
			(u64)(b >> 64), (u64)b);
	}
	failures++;
}

static u64 state = 0x9e3779b97f4a7c15ULL;

static u64 next_u64(void) {
	// xorshift64*
	state ^= state >> 12;
	state ^= state << 25;
	state ^= state >> 27;
	return state * 0x2545f4914f6cdd1dULL;
}

int main(void) {
	const u128 max = ~(u128)0;
	const u128 edges[] = {
		1, 2, 3, 0xffffffffffffffffULL, (u128)1 << 63, (u128)1 << 64, ((u128)1 << 64) + 1,
		((u128)1 << 64) - 1, (u128)3 << 64, (u128)1 << 127, max, max - 1, max >> 1,
		((u128)8 << 64) | 5, (u128)2 << 64,
	};
	const int n_edges = sizeof(edges) / sizeof(edges[0]);
	for (int i = 0; i < n_edges; i++) {
		for (int j = 0; j < n_edges; j++) {
			check(edges[i], edges[j]);
		}
	}
	for (int i = 0; i < 400000; i++) {
		u128 a = ((u128)next_u64() << 64) | next_u64();
		u128 b = ((u128)next_u64() << 64) | next_u64();
		switch (i % 5) {
		case 1: // 64-bit divisor
			b >>= 64 + next_u64() % 64;
			break;
		case 2: // arbitrary width divisor
			b >>= next_u64() % 128;
			break;
		case 3: // power of two divisor
			b = (u128)1 << (next_u64() % 128);
			break;
		case 4: // divisor high word is a power of two, low word zero
			b = (u128)1 << (64 + next_u64() % 64);
			a |= 1;
			break;
		}
		if (b == 0) {
			b = 1;
		}
		check(a, b);
	}
	if (failures != 0) {
		printf("%d wrong results\n", failures);
		return 1;
	}
	puts("ok");
	return 0;
}
#endif

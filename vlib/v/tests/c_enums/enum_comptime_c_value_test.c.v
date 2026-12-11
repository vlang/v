#include <stdio.h>
#include "@VMODROOT/vlib/v/tests/c_enums/lowercase_c_enum.h"

// The loop keeps these helpers out of reach of the checker's straight-line enum folding,
// so only compile-time evaluation can compute them inside a C-symbolic initializer.
@[comptime]
fn triangular(n int) int {
	mut total := 0
	for i in 1 .. n + 1 {
		total += i
	}
	return total
}

enum LoopHelper {
	base     = 2
	symbolic = C.enum_first_opt + triangular(4)
	member   = C.enum_first_opt + triangular(int(LoopHelper.base))
	branch   = if C.enum_first_opt > 0 { triangular(6) } else { triangular(5) }
	explicit = C.enum_first_opt + $comptime(triangular(7))
	next
}

enum FromC {
	first = C.enum_first_opt
	next
}

const c_backed = C.SEEK_END
const symbolic_const = C.SEEK_END + triangular(5)
// Initializers that read a value computed by C stay runtime computations.
// Explicit requests inside them still run during compilation.
const from_c_const = c_backed + triangular(3)
const from_c_member = triangular(int(FromC.next)) + $comptime(triangular(2))

fn test_comptime_calls_evaluate_beside_c_values() {
	assert int(LoopHelper.base) == 2
	assert int(LoopHelper.symbolic) == 13
	assert int(LoopHelper.member) == 6
	assert int(LoopHelper.branch) == 21
	assert int(LoopHelper.explicit) == 31
	assert int(LoopHelper.next) == 32
	assert symbolic_const == C.SEEK_END + 15
	assert from_c_const == C.SEEK_END + 6
	assert from_c_member == 13
}

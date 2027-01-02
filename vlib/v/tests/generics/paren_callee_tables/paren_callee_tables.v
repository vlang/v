@[has_globals]
module paren_callee_tables

pub const second = 1
pub const ops = [fn (x int) int {
	return x + 1
}, fn (x int) int {
	return x - 1
}]

__global paren_callee_global_index = 1

pub struct Box[T] {
pub:
	value T
}

pub fn kind[T]() string {
	return T.name
}

pub fn pair[A, B](a A, b B) string {
	return '${A.name}:${a},${B.name}:${b}'
}

// call_global_op calls an entry of the table through a global index.
pub fn call_global_op(x int) int {
	return (ops[paren_callee_global_index])(x)
}

pub const by_fixed_array = {
	[0, 0]!: ops[0]
	[1, 2]!: ops[1]
}

// call_last_ops calls an entry through constants of a translated file of this module.
pub fn call_last_ops(x int) []int {
	return [(ops[LAST_OP])(x), (ops[LastOp])(x)]
}

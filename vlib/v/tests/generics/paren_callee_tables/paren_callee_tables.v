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

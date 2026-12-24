module wasm_result_helper

fn inner() !int { return error('empty') }

// read reads the error in an or block.
pub fn read() !int {
	value := inner() or {
		println(err.msg())
		-7
	}
	return value
}

// read_generic reads the error in a specialized function.
pub fn read_generic[T](fallback T) !T {
	if value := inner() {
		println(value)
	} else {
		println(err.msg())
	}
	return fallback
}

// fallback handles the failure without reading the error.
pub fn fallback() !int {
	value := inner() or { -7 }
	return value
}

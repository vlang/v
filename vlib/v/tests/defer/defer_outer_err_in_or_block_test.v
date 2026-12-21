// A defer that uses an outer `err` sees that `err` when the function returns from an
// `or` block, which has its own `err` for the error (vlang/v#35469).
fn fail() !int {
	return error('inner')
}

fn param_err(err IError, mut seen []string) int {
	defer {
		seen << err.msg()
	}
	fail() or { return 1 }
	return 0
}

fn local_err(mut seen []string) int {
	err := error('local')
	defer {
		seen << err.msg()
	}
	fail() or { return 1 }
	return 0
}

fn or_block_defer(mut seen []string) int {
	fail() or {
		defer {
			seen << err.msg()
		}
		return 1
	}
	return 0
}

fn string_err(err string, mut seen []string) int {
	defer {
		seen << err
	}
	fail() or {
		seen << err.msg()
		return 1
	}
	return 0
}

fn test_defer_sees_outer_err_in_or_block() {
	mut seen := []string{}
	assert param_err(error('outer'), mut seen) == 1
	assert local_err(mut seen) == 1
	assert or_block_defer(mut seen) == 1
	assert string_err('text', mut seen) == 1
	assert seen == ['outer', 'local', 'inner', 'inner', 'text']
}

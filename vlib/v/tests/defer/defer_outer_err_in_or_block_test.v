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

fn assign_string_err(mut seen []string) int {
	mut err := 'outer'
	defer {
		seen << err
	}
	defer {
		err = 'changed ' + err
	}
	fail() or {
		seen << err.msg()
		return 1
	}
	return 0
}

fn assign_ierror_err(mut seen []string) int {
	mut err := error('outer')
	defer {
		seen << err.msg()
	}
	defer {
		err = error('changed ' + err.msg())
	}
	fail() or {
		seen << err.msg()
		return 1
	}
	return 0
}

fn append_array_err(suffix string, mut seen []string) int {
	mut err := ['a' + suffix]
	defer {
		seen << err
	}
	defer {
		err << 'b' + suffix
		err[0] = 'c' + suffix
	}
	fail() or {
		seen << err.msg()
		return 1
	}
	return 0
}

fn nested_or_blocks(err string, mut seen []string) int {
	defer {
		seen << err
	}
	fail() or {
		first := err.msg()
		defer {
			seen << 'first ' + first + ' ' + err.msg()
		}
		other() or {
			seen << err.msg()
			return 1
		}
		0
	}
	return 0
}

fn other() ! {
	return error('other')
}

fn propagated(err string, mut seen []string) !int {
	defer {
		seen << err
	}
	value := fail()!
	return value
}

fn if_guard(err string, mut seen []string) int {
	defer {
		seen << err
	}
	if value := fail() {
		return value
	} else {
		seen << err.msg()
		return 1
	}
}

fn test_deferred_writes_reach_outer_err() {
	mut seen := []string{}
	assert assign_string_err(mut seen) == 1
	assert seen == ['inner', 'changed outer']
	seen.clear()
	assert assign_ierror_err(mut seen) == 1
	assert seen == ['inner', 'changed outer']
	seen.clear()
	assert append_array_err('x', mut seen) == 1
	assert seen == ['inner', 'cx', 'bx']
}

fn test_nested_and_propagated_errors() {
	mut seen := []string{}
	assert nested_or_blocks('text', mut seen) == 1
	assert seen == ['other', 'first inner inner', 'text']
	seen.clear()
	mut message := ''
	propagated('text', mut seen) or { message = err.msg() }
	assert message == 'inner'
	assert seen == ['text']
	seen.clear()
	assert if_guard('text', mut seen) == 1
	assert seen == ['inner', 'text']
}

fn fn_defer_param_err(err IError, mut seen []string) int {
	if err.msg() != '' {
		defer(fn) {
			seen << err.msg()
		}
	}
	fail() or { return 1 }
	return 0
}

fn fn_defer_local_err(mut seen []string) int {
	for i in 0 .. 1 {
		mut err := 'local${i}'
		defer(fn) {
			seen << err
		}
		defer(fn) {
			err += ' changed'
		}
	}
	fail() or {
		seen << err.msg()
		return 1
	}
	return 0
}

fn fn_defer_err_after_or_block(mut seen []string) int {
	fail() or {
		seen << err.msg()
		0
	}
	err := 'later'
	// `defer(fn)` directly in the function scope is a warning, and an error with `-W`.
	if err != '' {
		defer(fn) {
			seen << err
		}
	}
	return 1
}

fn fn_defer_or_block_err(mut seen []string) int {
	fail() or {
		defer(fn) {
			seen << err.msg()
		}
		0
	}
	other() or {
		seen << err.msg()
		return 1
	}
	return 0
}

fn test_fn_defer_sees_outer_err_in_or_block() {
	mut seen := []string{}
	assert fn_defer_param_err(error('outer'), mut seen) == 1
	assert seen == ['outer']
	seen.clear()
	assert fn_defer_local_err(mut seen) == 1
	assert seen == ['inner', 'local0 changed']
	seen.clear()
	assert fn_defer_err_after_or_block(mut seen) == 1
	assert seen == ['inner', 'later']
	seen.clear()
	assert fn_defer_or_block_err(mut seen) == 1
	assert seen == ['other', 'inner']
}

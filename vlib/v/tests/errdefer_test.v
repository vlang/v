// Tests for `errdefer`, which runs its block only when the enclosing scope
// exits with an error: an error `return`, `?`/`!` propagation, or an `or`
// block that returns the error. It shares the LIFO order of `defer`.

fn failing(ok bool) !int {
	if ok {
		return 1
	}
	return error('boom')
}

fn optional_failing(ok bool) ?int {
	if ok {
		return 1
	}
	return none
}

fn success_with_errdefer(mut log []string) !int {
	defer {
		log << 'defer'
	}
	errdefer {
		log << 'errdefer'
	}
	return 5
}

fn error_return_with_errdefer(mut log []string) !int {
	defer {
		log << 'defer'
	}
	errdefer {
		log << 'errdefer'
	}
	return error('explicit')
}

fn result_propagation(ok bool, mut log []string) !int {
	errdefer {
		log << 'errdefer'
	}
	return failing(ok)!
}

fn option_propagation(ok bool, mut log []string) ?int {
	errdefer {
		log << 'errdefer'
	}
	x := optional_failing(ok)?
	return x
}

fn or_return(ok bool, mut log []string) !int {
	errdefer {
		log << 'errdefer'
	}
	return failing(ok) or { return err }
}

fn lifo(fail bool, mut log []string) !int {
	defer {
		log << 'd1'
	}
	errdefer {
		log << 'e1'
	}
	defer {
		log << 'd2'
	}
	errdefer {
		log << 'e2'
	}
	if fail {
		return error('lifo')
	}
	return 0
}

fn nested_blocks(mut log []string) !int {
	errdefer {
		log << 'outer'
	}
	{
		errdefer {
			log << 'inner-block'
		}
	}
	for i in 0 .. 3 {
		defer {
			log << 'iter-${i}'
		}
		errdefer {
			log << 'iter-err-${i}'
		}
		if i == 1 {
			return error('stop')
		}
	}
	return 0
}

fn capture_and_mutate(mut log []string) !int {
	mut n := 5
	errdefer {
		log << 'captured ${n}'
		n = 99
		log << 'mutated ${n}'
	}
	n = 42
	return error('capture')
}

fn panics(mut log []string) {
	defer {
		log << 'defer'
	}
	errdefer {
		log << 'errdefer'
	}
	panic('boom')
}

fn recover_from_panic(mut log []string) {
	defer {
		recover()
	}
	panics(mut log)
}

fn plain_return(mut log []string) int {
	errdefer {
		log << 'errdefer'
	}
	return 3
}

fn test_errdefer_does_not_run_on_success() {
	mut log := []string{}
	_ = success_with_errdefer(mut log)!
	assert log == ['defer'], 'success exit: ${log}'
}

fn test_errdefer_runs_on_explicit_error_return() {
	mut log := []string{}
	_ = error_return_with_errdefer(mut log) or { 0 }
	assert log == ['errdefer', 'defer'], 'error return: ${log}'
}

fn test_errdefer_runs_on_result_propagation() {
	mut log := []string{}
	_ = result_propagation(false, mut log) or { 0 }
	assert log == ['errdefer'], '! propagation failure: ${log}'
	log = []
	_ = result_propagation(true, mut log)!
	assert log == [], '! propagation success: ${log}'
}

fn errdefer(mut log []string) {
	log << 'called'
}

fn test_errdefer_identifier_call() {
	// `errdefer` stays a valid identifier: a call at statement start is an
	// ordinary call, not a defer statement.
	mut log := []string{}
	errdefer(mut log)
	assert log == ['called'], 'errdefer call: ${log}'
}

fn test_errdefer_skipped_on_option_propagation() {
	// `?` propagation of `none` is absence, not failure: errdefers must not
	// run on either the `none` exit or the successful exit.
	mut log := []string{}
	_ = option_propagation(false, mut log) or { 0 }
	assert log == [], '? propagation none: ${log}'
	log = []
	assert option_propagation(true, mut log) or { -1 } == 1
	assert log == [], '? propagation success: ${log}'
}

fn test_errdefer_runs_on_or_return_err() {
	mut log := []string{}
	_ = or_return(false, mut log) or { 0 }
	assert log == ['errdefer'], 'or return err failure: ${log}'
	log = []
	_ = or_return(true, mut log)!
	assert log == [], 'or return err success: ${log}'
}

fn test_errdefer_lifo_with_defer() {
	mut log := []string{}
	_ = lifo(true, mut log) or { 0 }
	assert log == ['e2', 'd2', 'e1', 'd1'], 'error LIFO: ${log}'
	log = []
	_ = lifo(false, mut log)!
	assert log == ['d2', 'd1'], 'success LIFO: ${log}'
}

fn test_errdefer_in_nested_blocks_and_loops() {
	mut log := []string{}
	_ = nested_blocks(mut log) or { 0 }
	// The inner block and the first loop iteration exit normally, so their
	// errdefers are discarded; only the pending ones run on the error return.
	assert log == ['iter-0', 'iter-err-1', 'iter-1', 'outer'], 'nested: ${log}'
}

fn test_errdefer_captures_and_mutates_a_local() {
	mut log := []string{}
	_ = capture_and_mutate(mut log) or { 0 }
	assert log == ['captured 42', 'mutated 99'], 'capture: ${log}'
}

fn test_errdefer_does_not_run_on_panic() {
	mut log := []string{}
	recover_from_panic(mut log)
	assert log == ['defer'], 'panic: ${log}'
}

fn test_errdefer_never_runs_without_an_error_exit() {
	mut log := []string{}
	assert plain_return(mut log) == 3
	assert log == [], 'plain return: ${log}'
}

// vtest vflags: -autofree -gc none
// A deferred block that runs at an exit inside an `or` block uses the `err` visible where
// the `defer` is written, and the exit frees that `err`, not the error of the `or` block.
fn fail() !int {
	return error('inner')
}

fn assign_string(suffix string, mut seen []string) int {
	mut err := 'outer' + suffix
	defer {
		seen << err.clone()
	}
	defer {
		err = 'changed' + suffix
	}
	fail() or { return 1 }
	return 0
}

fn append_array(suffix string, mut seen []string) int {
	mut err := ['a' + suffix]
	defer {
		seen << err.join(' ')
	}
	defer {
		err << 'b' + suffix
	}
	fail() or { return 1 }
	return 0
}

fn assign_ierror(suffix string, mut seen []string) int {
	mut err := error('outer' + suffix)
	defer {
		seen << err.msg().clone()
	}
	defer {
		err = error('changed' + suffix)
	}
	fail() or { return 1 }
	return 0
}

fn read_params(err string, mut seen []string) int {
	if err != '' {
		defer(fn) {
			seen << 'fn ' + err
		}
	}
	defer {
		seen << err.clone()
	}
	fail() or {
		seen << err.msg().clone()
		return 1
	}
	return 0
}

fn propagate(suffix string, mut seen []string) !int {
	mut err := 'outer' + suffix
	defer {
		err = err + ' changed'
		seen << err.clone()
	}
	n := fail()!
	return n
}

fn test_deferred_blocks_use_and_free_outer_err() {
	for i in 0 .. 3 {
		suffix := i.str()
		mut seen := []string{}
		assert assign_string(suffix, mut seen) == 1
		assert append_array(suffix, mut seen) == 1
		assert assign_ierror(suffix, mut seen) == 1
		assert read_params('param' + suffix, mut seen) == 1
		propagate(suffix, mut seen) or { seen << err.msg().clone() }
		assert seen == ['changed${i}', 'a${i} b${i}', 'changed${i}', 'inner', 'fn param${i}',
			'param${i}', 'outer${i} changed', 'inner']
	}
}

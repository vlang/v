fn test_anon_fn_call() {
	anon_fn := fn () string {
		return test()
	}
	assert anon_fn() == 'Test'
}

fn test() string {
	return 'Test'
}

fn test_chained_closure_call() {
	make_adder := fn (x int) fn (int) int {
		return fn [x] (y int) int {
			return x + y
		}
	}
	assert make_adder(10)(20) == 30
	assert make_adder(-5)(8) == 3
	make_identity := fn () fn (int) int {
		return fn (x int) int {
			return x
		}
	}
	assert make_identity()(42) == 42
}

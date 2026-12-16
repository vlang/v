// A `defer` inside a block used as an expression (a branch of a `$if` expression, or an
// `unsafe {}` expression) runs at the end of that block, after its value is computed,
// the same as in a statement block. Both `$if` branches log the same text, so the
// expectations hold on every platform.

@[has_globals]
module main

struct Point {
	x int
	y int
}

fn decl_int(mut log []string) int {
	x := $if windows {
		defer {
			log << 'defer'
		}
		1
	} $else {
		defer {
			log << 'defer'
		}
		1
	}
	log << 'after ${x}'
	return x
}

fn test_defer_in_comptime_if_expr_runs_at_branch_end() {
	mut log := []string{}
	assert decl_int(mut log) == 1
	assert log == ['defer', 'after 1']
}

fn value_before_defer(mut log []string) (int, int) {
	mut n := 1
	x := $if windows {
		defer {
			n = 100
			log << 'defer'
		}
		n
	} $else {
		defer {
			n = 100
			log << 'defer'
		}
		n
	}
	log << 'after'
	return x, n
}

fn test_value_is_computed_before_the_defer_runs() {
	mut log := []string{}
	x, n := value_before_defer(mut log)
	assert x == 1
	assert n == 100
	assert log == ['defer', 'after']
}

fn branch_local(mut log []string) int {
	x := $if windows {
		tmp := 7
		defer {
			log << 'tmp=${tmp}'
		}
		tmp * 2
	} $else {
		tmp := 7
		defer {
			log << 'tmp=${tmp}'
		}
		tmp * 2
	}
	log << 'after ${x}'
	return x
}

fn test_defer_reads_a_branch_local_variable() {
	mut log := []string{}
	assert branch_local(mut log) == 14
	assert log == ['tmp=7', 'after 14']
}

fn string_and_struct(mut log []string) (string, Point) {
	s := $if windows {
		defer {
			log << 'defer s'
		}
		'abc'
	} $else {
		defer {
			log << 'defer s'
		}
		'abc'
	}
	p := $if windows {
		defer {
			log << 'defer p'
		}
		Point{
			x: 1
			y: 2
		}
	} $else {
		defer {
			log << 'defer p'
		}
		Point{
			x: 1
			y: 2
		}
	}
	log << 'after'
	return s, p
}

fn test_string_and_struct_values() {
	mut log := []string{}
	s, p := string_and_struct(mut log)
	assert s == 'abc'
	assert p == Point{1, 2}
	assert log == ['defer s', 'defer p', 'after']
}

fn identity(n int) int {
	return n
}

fn as_argument(mut log []string) int {
	r := identity($if windows {
		defer {
			log << 'defer'
		}
		3
	} $else {
		defer {
			log << 'defer'
		}
		3
	})
	log << 'after ${r}'
	return r
}

fn test_comptime_if_expr_as_call_argument() {
	mut log := []string{}
	assert as_argument(mut log) == 3
	assert log == ['defer', 'after 3']
}

fn as_return(mut log []string) int {
	return $if windows {
		defer {
			log << 'defer'
		}
		4
	} $else {
		defer {
			log << 'defer'
		}
		4
	}
}

fn test_comptime_if_expr_after_return() {
	mut log := []string{}
	assert as_return(mut log) == 4
	assert log == ['defer']
}

fn nested(mut log []string) int {
	x := $if windows {
		defer {
			log << 'outer'
		}
		y := $if windows {
			defer {
				log << 'inner'
			}
			2
		} $else {
			defer {
				log << 'inner'
			}
			2
		}
		log << 'y=${y}'
		y + 1
	} $else {
		defer {
			log << 'outer'
		}
		y := $if windows {
			defer {
				log << 'inner'
			}
			2
		} $else {
			defer {
				log << 'inner'
			}
			2
		}
		log << 'y=${y}'
		y + 1
	}
	log << 'after ${x}'
	return x
}

fn test_nested_comptime_if_exprs() {
	mut log := []string{}
	assert nested(mut log) == 3
	assert log == ['inner', 'y=2', 'outer', 'after 3']
}

fn several(mut log []string) int {
	x := $if windows {
		defer {
			log << 'first'
		}
		defer {
			log << 'second'
		}
		5
	} $else {
		defer {
			log << 'first'
		}
		defer {
			log << 'second'
		}
		5
	}
	log << 'after'
	return x
}

fn test_several_defers_run_last_first() {
	mut log := []string{}
	assert several(mut log) == 5
	assert log == ['second', 'first', 'after']
}

fn early_return(mut log []string, stop bool) int {
	x := $if windows {
		defer {
			log << 'defer'
		}
		if stop {
			return -1
		}
		5
	} $else {
		defer {
			log << 'defer'
		}
		if stop {
			return -1
		}
		5
	}
	log << 'after'
	return x
}

fn test_early_return_runs_the_defer_once() {
	mut log := []string{}
	assert early_return(mut log, true) == -1
	assert log == ['defer']
	log.clear()
	assert early_return(mut log, false) == 5
	assert log == ['defer', 'after']
}

fn fn_defer(mut log []string) int {
	x := $if windows {
		defer(fn) {
			log << 'fn defer'
		}
		6
	} $else {
		defer(fn) {
			log << 'fn defer'
		}
		6
	}
	log << 'after'
	return x
}

fn test_defer_fn_still_runs_at_function_end() {
	mut log := []string{}
	assert fn_defer(mut log) == 6
	assert log == ['after', 'fn defer']
}

fn fixed_and_option(mut log []string) ([3]int, ?int) {
	a := $if windows {
		defer {
			log << 'defer a'
		}
		[1, 2, 3]!
	} $else {
		defer {
			log << 'defer a'
		}
		[1, 2, 3]!
	}
	o := $if windows {
		defer {
			log << 'defer o'
		}
		?int(9)
	} $else {
		defer {
			log << 'defer o'
		}
		?int(9)
	}
	log << 'after'
	return a, o
}

fn test_fixed_array_and_option_values() {
	mut log := []string{}
	a, o := fixed_and_option(mut log)
	assert a == [1, 2, 3]!
	assert o? == 9
	assert log == ['defer a', 'defer o', 'after']
}

fn unsafe_expr(mut log []string) int {
	y := unsafe {
		defer {
			log << 'defer'
		}
		8
	}
	log << 'after ${y}'
	return y
}

fn test_defer_in_unsafe_block_expr() {
	mut log := []string{}
	assert unsafe_expr(mut log) == 8
	assert log == ['defer', 'after 8']
}

fn unsafe_as_argument(mut log []string) int {
	r := identity(unsafe {
		defer {
			log << 'arg defer'
		}
		3
	})
	log << 'after ${r}'
	return r
}

fn unsafe_as_return(mut log []string) int {
	return unsafe {
		defer {
			log << 'return defer'
		}
		4
	}
}

fn unsafe_nested(mut log []string) int {
	x := $if windows {
		defer {
			log << 'outer'
		}
		unsafe {
			defer {
				log << 'inner'
			}
			5
		}
	} $else {
		defer {
			log << 'outer'
		}
		unsafe {
			defer {
				log << 'inner'
			}
			5
		}
	}
	log << 'after ${x}'
	return x
}

fn test_defer_in_unsafe_block_expr_as_argument_return_and_nested() {
	mut log := []string{}
	assert unsafe_as_argument(mut log) == 3
	assert log == ['arg defer', 'after 3']
	log.clear()
	assert unsafe_as_return(mut log) == 4
	assert log == ['return defer']
	log.clear()
	assert unsafe_nested(mut log) == 5
	assert log == ['inner', 'outer', 'after 5']
}

fn make_fixed() [3]int {
	return [7, 8, 9]!
}

fn first_of(a [3]int) int {
	return a[0]
}

fn fixed_sources(mut log []string) ([3]int, [3]int, int, [3]int) {
	mut src := [1, 2, 3]!
	from_var := $if windows {
		defer {
			src[0] = 0
			log << 'defer var'
		}
		src
	} $else {
		defer {
			src[0] = 0
			log << 'defer var'
		}
		src
	}
	from_call := $if windows {
		defer {
			log << 'defer call'
		}
		make_fixed()
	} $else {
		defer {
			log << 'defer call'
		}
		make_fixed()
	}
	as_arg := first_of($if windows {
		defer {
			src[0] = 5
			log << 'defer arg'
		}
		src
	} $else {
		defer {
			src[0] = 5
			log << 'defer arg'
		}
		src
	})
	log << 'after'
	return from_var, from_call, as_arg, src
}

fn test_fixed_array_values_from_a_variable_a_call_and_as_an_argument() {
	mut log := []string{}
	from_var, from_call, as_arg, src := fixed_sources(mut log)
	assert from_var == [1, 2, 3]!
	assert from_call == [7, 8, 9]!
	assert as_arg == 0
	assert src == [5, 2, 3]!
	assert log == ['defer var', 'defer call', 'defer arg', 'after']
}

fn none_tail(mut log []string, fail bool) ?int {
	if fail {
		return $if windows {
			defer {
				log << 'defer none'
			}
			log << 'stmt'
			none
		} $else {
			defer {
				log << 'defer none'
			}
			log << 'stmt'
			none
		}
	}
	return 4
}

fn test_return_of_a_block_ending_in_none_runs_its_statements_and_defer() {
	mut log := []string{}
	assert none_tail(mut log, true) == none
	assert log == ['stmt', 'defer none']
	assert none_tail(mut log, false)? == 4
	assert log == ['stmt', 'defer none']
}

fn nested_none_tail(mut log []string) ?int {
	return $if windows {
		defer {
			log << 'defer outer'
		}
		$if windows {
			log << 'inner'
			none
		} $else {
			none
		}
	} $else {
		defer {
			log << 'defer outer'
		}
		$if !windows {
			log << 'inner'
			none
		} $else {
			none
		}
	}
}

fn test_return_of_nested_blocks_ending_in_none() {
	mut log := []string{}
	assert nested_none_tail(mut log) == none
	assert log == ['inner', 'defer outer']
}

fn value_tail(mut log []string) ?int {
	return $if windows {
		defer {
			log << 'defer value'
		}
		log << 'stmt value'
		7
	} $else {
		defer {
			log << 'defer value'
		}
		log << 'stmt value'
		7
	}
}

fn test_return_of_a_block_ending_in_a_value_keeps_the_value() {
	mut log := []string{}
	assert value_tail(mut log)? == 7
	assert log == ['stmt value', 'defer value']
}

fn generic_none_tail[T](mut log []string) ?T {
	return $if windows {
		defer {
			log << 'defer generic'
		}
		log << 'stmt generic'
		none
	} $else {
		defer {
			log << 'defer generic'
		}
		log << 'stmt generic'
		none
	}
}

fn test_return_of_a_block_ending_in_none_in_a_generic_option_function() {
	mut log := []string{}
	assert generic_none_tail[int](mut log) == none
	assert log == ['stmt generic', 'defer generic']
}

fn logged_arg(mut log []string, v ?int) ?int {
	log << 'called'
	return v
}

fn call_with_a_none_argument(mut log []string) ?int {
	return logged_arg(mut log, none)
}

fn test_return_of_a_call_whose_last_argument_is_none_makes_the_call() {
	mut log := []string{}
	assert call_with_a_none_argument(mut log) == none
	assert log == ['called']
}

// The value kinds and ways out of a block crossed in one table. Each row yields a value of
// its kind from a `$if` branch with a defer, once per way out: the defer must run exactly
// once each time the block is entered, after the value is made. A new value kind is a row.
enum BlockExit {
	normal
	return_
	break_
	continue_
}

interface Shape {
	area() int
}

fn (p Point) area() int {
	return p.x * p.y
}

type Number = int | string

type Meters = int

// same_value_row sends `want` through the block for one way out and records the log as `name`.
fn same_value_row[T](mut rows map[string][]string, name string, exit BlockExit, want T) {
	mut log := []string{}
	value_through_block(mut log, exit, fn [want] [T]() T {
		return want
	}, fn [want] [T](v T) bool {
		return v == want
	})
	rows[name] = log
}

fn block_exits() []BlockExit {
	return [.normal, .return_, .break_, .continue_]
}

// expected_log is the log of one row for one way out: `continue` enters the block twice.
fn expected_log(exit BlockExit) []string {
	return match exit {
		.normal { ['value', 'defer', 'ok'] }
		.return_, .break_ { ['defer'] }
		.continue_ { ['defer', 'value', 'defer', 'ok'] }
	}
}

fn value_through_block[T](mut log []string, exit BlockExit, make fn () T, check fn (T) bool) {
	for i in 0 .. 2 {
		v := $if windows {
			defer {
				log << 'defer'
			}
			if exit == .return_ {
				return
			}
			if exit == .break_ && i == 0 {
				break
			}
			if exit == .continue_ && i == 0 {
				continue
			}
			log << 'value'
			make()
		} $else {
			defer {
				log << 'defer'
			}
			if exit == .return_ {
				return
			}
			if exit == .break_ && i == 0 {
				break
			}
			if exit == .continue_ && i == 0 {
				continue
			}
			log << 'value'
			make()
		}
		log << if check(v) { 'ok' } else { 'bad' }
		return
	}
}

// two_values logs 'value' itself: a `log << ...` statement right before a multi-return call
// in a block is paired with the call as the two values (on base too), a separate bug.
fn two_values(mut log []string) (int, string) {
	log << 'value'
	return 7, 'seven'
}

// multi_through_block is the multi-return row: a type parameter cannot hold two values.
fn multi_through_block(mut log []string, exit BlockExit) {
	for i in 0 .. 2 {
		a, b := $if windows {
			defer {
				log << 'defer'
			}
			if exit == .return_ {
				return
			}
			if exit == .break_ && i == 0 {
				break
			}
			if exit == .continue_ && i == 0 {
				continue
			}
			two_values(mut log)
		} $else {
			defer {
				log << 'defer'
			}
			if exit == .return_ {
				return
			}
			if exit == .break_ && i == 0 {
				break
			}
			if exit == .continue_ && i == 0 {
				continue
			}
			two_values(mut log)
		}
		log << if a == 7 && b == 'seven' { 'ok' } else { 'bad' }
		return
	}
}

fn log_value(mut log []string) {
	log << 'value'
}

// void_through_block is the void row: the branch ends in a call that yields nothing. Such a
// `$if` has no value to assign (a read of the variable is refused with `expression does not
// return a value`), so this is the statement form; the generator's void path for an expression
// block is pinned by block_expr_defer_test.v.
fn void_through_block(mut log []string, exit BlockExit) {
	for i in 0 .. 2 {
		$if windows {
			defer {
				log << 'defer'
			}
			if exit == .return_ {
				return
			}
			if exit == .break_ && i == 0 {
				break
			}
			if exit == .continue_ && i == 0 {
				continue
			}
			log_value(mut log)
		} $else {
			defer {
				log << 'defer'
			}
			if exit == .return_ {
				return
			}
			if exit == .break_ && i == 0 {
				break
			}
			if exit == .continue_ && i == 0 {
				continue
			}
			log_value(mut log)
		}
		log << 'ok'
		return
	}
}

fn test_every_value_kind_through_every_way_out_of_a_block() {
	shared_point := &Point{2, 3}
	for exit in block_exits() {
		want := expected_log(exit)
		mut rows := map[string][]string{}
		mut log := []string{}
		value_through_block(mut log, exit, fn () int {
			return 5
		}, fn (v int) bool {
			return v == 5
		})
		rows['int'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () string {
			return 'text'
		}, fn (v string) bool {
			return v == 'text'
		})
		rows['string'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () Point {
			return Point{1, 2}
		}, fn (v Point) bool {
			return v == Point{1, 2}
		})
		rows['struct'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () [3]int {
			return [4, 5, 6]!
		}, fn (v [3]int) bool {
			return v == [4, 5, 6]!
		})
		rows['fixed array'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () ?int {
			return 8
		}, fn (v ?int) bool {
			return (v or { 0 }) == 8
		})
		rows['option'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () []int {
			return [1, 2]
		}, fn (v []int) bool {
			return v == [1, 2]
		})
		rows['array'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () map[string]int {
			return {
				'a': 1
			}
		}, fn (v map[string]int) bool {
			return v == {
				'a': 1
			}
		})
		rows['map'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () fn () int {
			return fn () int {
				return 9
			}
		}, fn (v fn () int) bool {
			return v() == 9
		})
		rows['fn value'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () Shape {
			return Point{3, 4}
		}, fn (v Shape) bool {
			return v.area() == 12
		})
		rows['interface'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn [shared_point] () &Point {
			return shared_point
		}, fn [shared_point] (v &Point) bool {
			return voidptr(v) == voidptr(shared_point)
		})
		rows['reference'] = log.clone()
		log.clear()
		multi_through_block(mut log, exit)
		rows['multi-return'] = log.clone()
		log.clear()
		void_through_block(mut log, exit)
		rows['void'] = log.clone()
		// The other variants of types.Type that a value can have: each primitive, char, rune,
		// int, uint, enum, sum type, alias, channel and Result.
		same_value_row(mut rows, 'i8', exit, i8(-3))
		same_value_row(mut rows, 'i16', exit, i16(-300))
		same_value_row(mut rows, 'i32', exit, i32(-70000))
		same_value_row(mut rows, 'i64', exit, i64(-5000000000))
		same_value_row(mut rows, 'u8', exit, u8(200))
		same_value_row(mut rows, 'u16', exit, u16(60000))
		same_value_row(mut rows, 'u32', exit, u32(4000000000))
		same_value_row(mut rows, 'u64', exit, u64(18000000000000000000))
		same_value_row(mut rows, 'f32', exit, f32(1.5))
		same_value_row(mut rows, 'f64', exit, 2.25)
		same_value_row(mut rows, 'bool', exit, true)
		same_value_row(mut rows, 'char', exit, char(`z`))
		same_value_row(mut rows, 'rune', exit, `é`)
		same_value_row(mut rows, 'negative int', exit, int(-9))
		same_value_row(mut rows, 'uint', exit, uint(9))
		same_value_row(mut rows, 'enum', exit, BlockExit.break_)
		same_value_row(mut rows, 'sum type', exit, Number('six'))
		same_value_row(mut rows, 'alias', exit, Meters(11))
		same_value_row(mut rows, 'nil', exit, unsafe { voidptr(nil) })
		ch := chan int{cap: 1}
		log.clear()
		value_through_block(mut log, exit, fn [ch] () chan int {
			return ch
		}, fn [ch] (v chan int) bool {
			return voidptr(v) == voidptr(ch)
		})
		rows['channel'] = log.clone()
		log.clear()
		value_through_block(mut log, exit, fn () !int {
			return 12
		}, fn (v !int) bool {
			return (v or { 0 }) == 12
		})
		rows['result'] = log.clone()
		for kind, got in rows {
			assert got == want, '${kind} through ${exit}: ${got}'
		}
		assert rows.len == 33
	}
}

// labelled_continue leaves the block by a `continue` to an outer loop's label on the first
// pass, then yields a value on the second: the defer runs once per entry.
fn labelled_continue(mut log []string) {
	outer: for i in 0 .. 2 {
		for _ in 0 .. 1 {
			v := $if windows {
				defer {
					log << 'defer'
				}
				if i == 0 {
					continue outer
				}
				7
			} $else {
				defer {
					log << 'defer'
				}
				if i == 0 {
					continue outer
				}
				7
			}
			log << 'value ${v}'
		}
	}
}

fn test_labelled_continue_out_of_a_block_runs_its_defer() {
	mut log := []string{}
	labelled_continue(mut log)
	assert log == ['defer', 'defer', 'value 7']
}

fn may_fail(fail bool) !int {
	if fail {
		return error('failed')
	}
	return 3
}

// propagated leaves the block by `!` propagation when `fail` is set: the defer runs once either way.
fn propagated(mut log []string, fail bool) !int {
	v := $if windows {
		defer {
			log << 'defer'
		}
		may_fail(fail)!
	} $else {
		defer {
			log << 'defer'
		}
		may_fail(fail)!
	}
	log << 'value ${v}'
	return v
}

fn test_propagation_out_of_a_block_runs_its_defer() {
	mut log := []string{}
	assert propagated(mut log, false) or { 0 } == 3
	assert log == ['defer', 'value 3']
	log.clear()
	assert propagated(mut log, true) or { -1 } == -1
	assert log == ['defer']
}

// none_tail_in_multi_return: a block ending in `none` outside a single-value return keeps its
// defer and compiles: the `none` takes the context's Option type (here an element of a
// multi-value return), so it is written after the defers rather than held in a temporary of
// the generic Option type.
fn none_tail_in_multi_return(mut log []string) (?int, int) {
	return $if windows {
		defer {
			log << 'defer'
		}
		log << 'stmt'
		none
	} $else {
		defer {
			log << 'defer'
		}
		log << 'stmt'
		none
	}, 2
}

fn nested_none_tail_in_multi_return(mut log []string) (?int, int) {
	return $if windows {
		defer {
			log << 'outer'
		}
		$if windows {
			defer {
				log << 'inner'
			}
			log << 'stmt'
			none
		} $else {
			defer {
				log << 'inner'
			}
			log << 'stmt'
			none
		}
	} $else {
		defer {
			log << 'outer'
		}
		$if windows {
			defer {
				log << 'inner'
			}
			log << 'stmt'
			none
		} $else {
			defer {
				log << 'inner'
			}
			log << 'stmt'
			none
		}
	}, 3
}

fn test_block_ending_in_none_in_a_multi_value_return() {
	mut log := []string{}
	a, b := none_tail_in_multi_return(mut log)
	assert a == none
	assert b == 2
	assert log == ['stmt', 'defer']
	log.clear()
	c, d := nested_none_tail_in_multi_return(mut log)
	assert c == none
	assert d == 3
	assert log == ['stmt', 'inner', 'outer']
}

__global fcall_count = int(0)

fn f1() {
	println(1)
	fcall_count++
}

fn f2() {
	println(2)
	fcall_count++
}

fn f3(f fn ()) {
	f()
}

fn func_defer() {
	mut func := f1
	println('Before')
	defer {
		func()
	}
	defer {
		f3(func)
	}
	func = f2
	println('After')
	assert true
}

fn test_defer_with_fn_var() {
	func_defer()
	assert fcall_count == 2
}

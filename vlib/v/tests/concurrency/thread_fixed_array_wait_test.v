import math { sqrt }

type Triple = [3]u32

struct Holder {
mut:
	ids [3]u32
}

fn ids(base u32) [3]u32 {
	return [base, base + 1, base + 2]!
}

fn triple() Triple {
	return Triple([u32(7), 8, 9]!)
}

fn sum(values [3]u32) u32 {
	return values[0] + values[1] + values[2]
}

fn joined(base u32) [3]u32 {
	handle := spawn ids(base)
	return handle.wait()
}

fn test_wait_assigns_a_fixed_array_result() {
	mut out := [3]u32{}
	handle := spawn ids(1)
	out = handle.wait()
	assert out == [u32(1), 2, 3]!
	declared_handle := spawn ids(4)
	declared := declared_handle.wait()
	assert declared == [u32(4), 5, 6]!
}

fn test_wait_result_is_used_as_a_fixed_array_value() {
	assert joined(10) == [u32(10), 11, 12]!
	arg := spawn ids(1)
	assert sum(arg.wait()) == 6
	indexed := spawn ids(20)
	assert indexed.wait()[2] == 22
	mut holder := Holder{}
	field := spawn ids(30)
	holder.ids = field.wait()
	assert holder.ids == [u32(30), 31, 32]!
	compared := spawn ids(70)
	assert compared.wait() == [u32(70), 71, 72]!
}

fn test_wait_returns_an_aliased_fixed_array() {
	handle := spawn triple()
	assert handle.wait() == Triple([u32(7), 8, 9]!)
}

fn test_wait_on_an_array_of_fixed_array_threads() {
	mut threads := []thread [3]u32{}
	threads << spawn ids(40)
	threads << spawn ids(50)
	assert threads.wait() == [[u32(40), 41, 42]!, [u32(50), 51, 52]!]
}

type IntWorker = thread int

type NestedIntWorker = IntWorker

type VoidWorker = thread

fn thread_alias_compute(n int) int {
	return n * 2
}

fn thread_alias_tick() {}

fn test_builtin_wait_collects_results_from_thread_handle_aliases() {
	mut workers := []NestedIntWorker{}
	workers << NestedIntWorker(spawn thread_alias_compute(1))
	workers << NestedIntWorker(spawn thread_alias_compute(2))
	assert workers.wait() == [2, 4]
}

fn test_builtin_wait_joins_void_thread_handle_aliases() {
	mut workers := []VoidWorker{}
	workers << VoidWorker(spawn thread_alias_tick())
	workers.wait()
}

fn test_assign_spawn_to_element() {
	mut threads := []thread{len: 1}

	threads[0] = spawn fn () {
		a := 1
		dump(a)
		assert true
	}()

	threads.wait()
}

fn get_hypot(a f64, b f64, start chan bool) f64 {
	_ := <-start or { panic(err) }
	return sqrt(a * a + b * b)
}

fn test_wait_on_pointer_to_thread_array() {
	worker_count := 32
	start := chan bool{cap: worker_count}
	mut threads := &[]thread f64{}
	for num in 1 .. worker_count + 1 {
		worker := go get_hypot(num, num, start)
		threads << worker
	}
	// Release the workers after collecting all their handles.
	for _ in 0 .. worker_count {
		start <- true
	}
	results := threads.wait()
	assert results.len == worker_count
	assert results[0] == 1.4142135623730951
	for i, result in results {
		n := f64(i + 1)
		assert result == sqrt(2 * n * n)
	}
}

fn test_fixed_array_of_threads() {
	mut avar := [8]thread string{}
	avar[0] = spawn printme()
	ret := avar[0].wait()
	assert ret == 'me'
}

fn printme() string {
	println('me')
	return 'me'
}

fn foo() bool {
	return true
}

fn test_fixed_array_of_threads_wait() {
	threads := [
		spawn foo(),
		spawn foo(),
	]!

	results := threads.wait()

	println(results)
	assert results == [true, true]
}

fn fixed_ok(n int) !int {
	if n < 0 {
		return error('fixed boom')
	}
	return n
}

fn test_fixed_array_of_threads_wait_result() {
	threads := [
		spawn fixed_ok(1),
		spawn fixed_ok(2),
	]!

	results := threads.wait() or { []int{} }

	assert results == [1, 2]
}

struct Struct {
	ch chan int
}

fn listen(ch chan int) int {
	value := <-ch
	if _ := <-ch {
		assert false, 'expected the channel to close after one value'
	}
	return value
}

fn test_fixed_array_channels_send_and_close() {
	mut array := [3]chan int{}
	mut listeners := []thread int{cap: array.len}
	for a in 0 .. array.len {
		listeners << spawn listen(array[a])
	}
	for i, a in array {
		a <- i
	}
	for c in array {
		c.close()
	}
	assert listeners.wait() == [0, 1, 2]
}

module crdt

fn must_get[T](r &LWWRegister[T]) T {
	return r.get() or { panic('expected LWWRegister to contain a value') }
}

fn merge_lww_in_order[T](replicas []LWWRegister[T]) LWWRegister[T] {
	mut result := replicas[0]
	for i in 1 .. replicas.len {
		result.merge(&replicas[i])
	}
	return result
}

fn test_lwwregister_initial_state() {
	mut empty := new_lwwregister[string]()
	assert empty.id() != ''
	assert empty.get() == none

	mut named := new_lwwregister_with_id[int]('node_a')
	assert named.id() == 'node_a'
	assert named.get() == none

	mut other := new_lwwregister[string]()
	assert other.id() != empty.id()
}

fn test_lwwregister_set_and_overwrite() {
	mut r := new_lwwregister_with_id[string]('node_a')
	r.set('first')
	assert must_get(&r) == 'first'

	r.set('second')
	assert must_get(&r) == 'second'

	// An empty string is a valid stored value, not an unset register.
	r.set('')
	assert must_get(&r) == ''

	mut n := new_lwwregister_with_id[int]('node_n')
	n.set(0)
	assert must_get(&n) == 0
	assert n.get() != none
}

fn test_lwwregister_merge_newer_timestamp_wins() {
	mut a := new_lwwregister_with_id[string]('node_a')
	mut b := new_lwwregister_with_id[string]('node_b')
	a.set_with_timestamp('older', 10)
	b.set_with_timestamp('newer', 20)

	mut ab := a
	ab.merge(&b)
	assert must_get(&ab) == 'newer'

	mut ba := b
	ba.merge(&a)
	assert must_get(&ba) == 'newer'
	assert ab == ba
}

fn test_lwwregister_merge_tie_breaks_by_writer_id() {
	mut a := new_lwwregister_with_id[string]('node_a')
	mut b := new_lwwregister_with_id[string]('node_b')
	a.set_with_timestamp('from_a', 100)
	b.set_with_timestamp('from_b', 100)

	mut ab := a
	ab.merge(&b)
	assert must_get(&ab) == 'from_b'

	mut ba := b
	ba.merge(&a)
	assert must_get(&ba) == 'from_b'
	assert ab == ba

	// Timestamp takes precedence over the writer identity tie-breaker.
	mut z := new_lwwregister_with_id[string]('node_z')
	mut y := new_lwwregister_with_id[string]('node_y')
	z.set_with_timestamp('old_z', 5)
	y.set_with_timestamp('new_y', 6)
	z.merge(&y)
	assert must_get(&z) == 'new_y'
}

fn test_lwwregister_merge_commutative_associative_idempotent() {
	mut a := new_lwwregister_with_id[string]('node_a')
	mut b := new_lwwregister_with_id[string]('node_b')
	mut c := new_lwwregister_with_id[string]('node_c')
	a.set_with_timestamp('a', 10)
	b.set_with_timestamp('b', 20)
	c.set_with_timestamp('c_tie', 20)

	mut ab := a
	ab.merge(&b)
	mut ba := b
	ba.merge(&a)
	assert ab == ba

	mut left := a
	left.merge(&b)
	left.merge(&c)
	mut right := b
	right.merge(&c)
	right.merge(&a)
	assert left == right
	assert must_get(&left) == 'c_tie'

	mut idempotent := c
	idempotent.merge(&c)
	idempotent.merge(&c)
	assert idempotent == c
}

fn test_lwwregister_merge_with_empty_and_source_unchanged() {
	mut empty := new_lwwregister_with_id[string]('empty')
	mut filled := new_lwwregister_with_id[string]('filled')
	filled.set_with_timestamp('value', 50)

	mut a := empty
	a.merge(&filled)
	assert must_get(&a) == 'value'

	mut b := filled
	b.merge(&empty)
	assert b == filled
	assert must_get(&b) == 'value'
	assert empty.get() == none
}

fn test_lwwregister_merge_does_not_mutate_other() {
	mut older := new_lwwregister_with_id[string]('old')
	mut newer := new_lwwregister_with_id[string]('new')
	older.set_with_timestamp('old_val', 1)
	newer.set_with_timestamp('new_val', 2)
	older.merge(&newer)
	assert must_get(&older) == 'new_val'
	assert must_get(&newer) == 'new_val'
}

fn test_lwwregister_stale_explicit_write_is_ignored() {
	mut r := new_lwwregister_with_id[string]('node_a')
	r.set_with_timestamp('current', 200)
	r.set_with_timestamp('stale', 100)
	r.set_with_timestamp('same_stamp', 200)
	assert must_get(&r) == 'current'

	// A local write with the same timestamp as a merged write loses to a greater writer id.
	mut lower := new_lwwregister_with_id[string]('node_a')
	mut higher := new_lwwregister_with_id[string]('node_b')
	higher.set_with_timestamp('from_higher', 300)
	lower.merge(&higher)
	lower.set_with_timestamp('local_tie', 300)
	assert must_get(&lower) == 'from_higher'
}

fn test_lwwregister_local_set_is_monotonic() {
	mut r := new_lwwregister_with_id[string]('node_a')
	far_future := i64(8000000000000000000)
	r.set_with_timestamp('future', far_future)
	// Local wall clock is below far_future, so set() must choose a strictly greater timestamp.
	r.set('after_future')
	assert must_get(&r) == 'after_future'

	mut other := new_lwwregister_with_id[string]('node_z')
	other.set_with_timestamp('older_than_local', far_future)
	mut merged := r
	merged.merge(&other)
	assert must_get(&merged) == 'after_future'
}

fn test_lwwregister_all_merge_orders_converge() {
	mut a := new_lwwregister_with_id[string]('node_a')
	mut b := new_lwwregister_with_id[string]('node_b')
	mut c := new_lwwregister_with_id[string]('node_c')
	a.set_with_timestamp('a', 10)
	b.set_with_timestamp('b', 20)
	c.set_with_timestamp('c', 20)

	orders := [
		[0, 1, 2],
		[0, 2, 1],
		[1, 0, 2],
		[1, 2, 0],
		[2, 0, 1],
		[2, 1, 0],
	]
	replicas := [a, b, c]
	for order in orders {
		mut ordered := []LWWRegister[string]{cap: order.len}
		for index in order {
			ordered << replicas[index]
		}
		merged := merge_lww_in_order(ordered)
		assert merged == c
		assert must_get(&merged) == 'c'
	}
}

fn test_lwwregister_equality() {
	mut a := new_lwwregister_with_id[string]('same')
	mut b := new_lwwregister_with_id[string]('same')
	assert a == b
	a.set_with_timestamp('x', 10)
	assert (a == b) == false
	b.set_with_timestamp('x', 10)
	assert a == b
	b.set_with_timestamp('y', 11)
	assert (a == b) == false
}

fn test_lwwregister_timestamp_exhaustion() {
	mut r := new_lwwregister_with_id[int]('node_a')
	r.set_with_timestamp(1, max_i64 - 1)
	r.set(2)
	assert r.timestamp == max_i64
	defer {
		message := recover() or { panic('expected timestamp exhaustion') }
		assert message == 'crdt: LWWRegister timestamp exhausted'
		assert must_get(&r) == 2
	}
	r.set(3)
}

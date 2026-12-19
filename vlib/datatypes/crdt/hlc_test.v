module crdt

fn test_hlc_initial_state_and_identity() {
	mut hlc := new_hlc_with_id('node_a')
	assert hlc.id() == 'node_a'
	ts := hlc.current()
	assert ts.physical == 0
	assert ts.logical == 0
	assert ts.replica == 'node_a'
	assert ts == hlc.current()

	mut random_hlc := new_hlc()
	assert random_hlc.id().len > 0
	assert random_hlc.current().replica == random_hlc.id()
}

fn test_hlc_tick_at_is_monotonic() {
	mut hlc := new_hlc_with_id('node_a')
	t1 := hlc.tick_at(1000)
	assert t1.physical == 1000
	assert t1.logical == 0
	assert t1.replica == 'node_a'

	// The same wall time advances the logical counter.
	t2 := hlc.tick_at(1000)
	assert t2.physical == 1000
	assert t2.logical == 1
	assert t1 < t2
	assert t1.compare(&t2) == -1
	assert t2.compare(&t1) == 1

	// A backwards wall clock keeps the physical time and advances the counter.
	t3 := hlc.tick_at(900)
	assert t3.physical == 1000
	assert t3.logical == 2
	assert t2 < t3
	assert hlc.current() == t3

	// A newer wall time resets the logical counter.
	t4 := hlc.tick_at(1001)
	assert t4.physical == 1001
	assert t4.logical == 0
	assert t3 < t4
}

fn test_hlc_receive_at_rules() {
	// Remote physical time behind local: keep local physical and bump logical.
	mut local_ahead := new_hlc_with_state('node_a', 100, 5)
	remote_behind := HLCTimestamp{
		physical: 80
		logical:  3
		replica:  'node_b'
	}
	ts := local_ahead.receive_at(&remote_behind, 90)
	assert ts.physical == 100
	assert ts.logical == 6
	assert ts.replica == 'node_a'

	// Equal physical time: logical is max(local, remote) + 1.
	mut equal_time := new_hlc_with_state('node_a', 100, 5)
	remote_equal := HLCTimestamp{
		physical: 100
		logical:  9
		replica:  'node_b'
	}
	ts2 := equal_time.receive_at(&remote_equal, 90)
	assert ts2.physical == 100
	assert ts2.logical == 10

	// Remote physical time ahead: adopt remote physical and bump its logical.
	mut behind := new_hlc_with_state('node_a', 100, 5)
	remote_ahead := HLCTimestamp{
		physical: 120
		logical:  2
		replica:  'node_b'
	}
	ts3 := behind.receive_at(&remote_ahead, 90)
	assert ts3.physical == 120
	assert ts3.logical == 3

	// Wall clock ahead of both: adopt wall time and reset logical to zero.
	mut wall_ahead := new_hlc_with_state('node_a', 100, 5)
	ts4 := wall_ahead.receive_at(&remote_behind, 130)
	assert ts4.physical == 130
	assert ts4.logical == 0

	// Wall clock equals local physical and is ahead of remote: bump local logical.
	mut wall_equal_local := new_hlc_with_state('node_a', 100, 5)
	ts5 := wall_equal_local.receive_at(&remote_behind, 100)
	assert ts5.physical == 100
	assert ts5.logical == 6

	// Wall clock equals remote physical and is ahead of local: adopt remote logical + 1.
	mut wall_equal_remote := new_hlc_with_state('node_a', 90, 5)
	remote_at_wall := HLCTimestamp{
		physical: 100
		logical:  4
		replica:  'node_b'
	}
	ts6 := wall_equal_remote.receive_at(&remote_at_wall, 100)
	assert ts6.physical == 100
	assert ts6.logical == 5
}

fn test_hlc_causal_message_chain() {
	mut a := new_hlc_with_id('node_a')
	mut b := new_hlc_with_id('node_b')
	send_a := a.tick_at(1000)
	recv_b := b.receive_at(&send_a, 1000)
	assert send_a < recv_b
	local_b := b.tick_at(1000)
	assert recv_b < local_b
	send_b := local_b
	recv_a := a.receive_at(&send_b, 999)
	assert send_b < recv_a
	assert a.current() == recv_a
	assert b.current() == send_b
}

fn test_hlc_timestamp_comparison_and_replica_tiebreak() {
	t0 := HLCTimestamp{
		physical: 9
		logical:  99
		replica:  'node_z'
	}
	t1 := HLCTimestamp{
		physical: 10
		logical:  2
		replica:  'node_a'
	}
	assert t0 < t1
	assert t1.compare(&t0) == 1
	assert t0.compare(&t1) == -1
	t2 := HLCTimestamp{
		physical: 10
		logical:  2
		replica:  'node_b'
	}
	t3 := HLCTimestamp{
		physical: 10
		logical:  3
		replica:  'node_a'
	}
	assert t1 < t2
	assert t2 < t3
	assert t1.compare(&t2) == -1
	assert t2.compare(&t1) == 1
	assert t1.compare(&t1) == 0
	assert t1 != t2
	assert t1 == HLCTimestamp{
		physical: 10
		logical:  2
		replica:  'node_a'
	}
}

fn test_hlc_restored_state_and_tick() {
	mut restored := new_hlc_with_state('node_a', 500, 7)
	cur := restored.current()
	assert cur.physical == 500
	assert cur.logical == 7
	assert cur.replica == 'node_a'
	next := restored.tick_at(500)
	assert next.physical == 500
	assert next.logical == 8
	next2 := restored.tick_at(600)
	assert next2.physical == 600
	assert next2.logical == 0
}

fn test_hlc_wall_clock_tick_and_receive() {
	mut a := new_hlc_with_id('node_a')
	mut b := new_hlc_with_id('node_b')
	sent := a.tick()
	assert sent.physical > 0
	assert sent == a.current()
	remote := b.tick()
	received := a.receive(&remote)
	assert sent < received
	assert a.current() == received
}

fn test_hlc_tick_at_counter_exhaustion() {
	mut hlc := new_hlc_with_state('node_a', 10, max_u64)
	defer {
		message := recover() or { panic('expected HLC logical counter exhaustion') }
		assert message == 'crdt: HLC logical counter exhausted for replica node_a'
		assert hlc.current().logical == max_u64
	}
	hlc.tick_at(5)
}

fn test_hlc_receive_at_equal_physical_counter_exhaustion() {
	mut hlc := new_hlc_with_state('node_a', 10, max_u64)
	remote := HLCTimestamp{
		physical: 10
		logical:  0
		replica:  'node_b'
	}
	defer {
		message := recover() or { panic('expected HLC logical counter exhaustion') }
		assert message == 'crdt: HLC logical counter exhausted for replica node_a'
		assert hlc.current().logical == max_u64
	}
	hlc.receive_at(&remote, 5)
}

fn test_hlc_receive_at_local_ahead_counter_exhaustion() {
	mut hlc := new_hlc_with_state('node_a', 10, max_u64)
	remote := HLCTimestamp{
		physical: 9
		logical:  0
		replica:  'node_b'
	}
	defer {
		message := recover() or { panic('expected HLC logical counter exhaustion') }
		assert message == 'crdt: HLC logical counter exhausted for replica node_a'
		assert hlc.current().logical == max_u64
	}
	hlc.receive_at(&remote, 5)
}

fn test_hlc_receive_at_remote_ahead_counter_exhaustion() {
	mut hlc := new_hlc_with_state('node_a', 9, 0)
	remote := HLCTimestamp{
		physical: 10
		logical:  max_u64
		replica:  'node_b'
	}
	defer {
		message := recover() or { panic('expected HLC logical counter exhaustion') }
		assert message == 'crdt: HLC logical counter exhausted for replica node_a'
		assert hlc.current().physical == 9
	}
	hlc.receive_at(&remote, 5)
}

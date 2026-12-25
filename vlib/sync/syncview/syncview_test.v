// vtest ownership
// vtest vflags: -ownership
module syncview

@[no_sync]
struct NonSync {
mut:
	x int
}

fn test_as_mut_requires_exclusive_owner() {
	mut view := new(NonSync{ x: 1 })
	mut inner := as_mut(mut view)
	inner.x += 41
	assert as_mut(mut view).x == 42
}

fn read_shared(shared view SyncView[NonSync]) {
	rlock view {
		_ := 0
	}
}

fn write_shared(shared view SyncView[NonSync]) {
	lock view {
		as_mut(mut view).x++
	}
}

fn test_syncview_crosses_thread_boundaries() {
	shared view := new(NonSync{ x: 1 })
	reader := spawn read_shared(shared view)
	writer := spawn write_shared(shared view)
	reader.wait()
	writer.wait()
	lock view {
		assert as_mut(mut view).x == 2
	}
}

fn test_syncview_channel_send() {
	ch := chan SyncView[NonSync]{cap: 1}
	ch <- new(NonSync{ x: 7 })
	mut received := <-ch
	assert as_mut(mut received).x == 7
}

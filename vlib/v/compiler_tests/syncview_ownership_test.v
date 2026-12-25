import os

const syncview_check_flags = ['-nocache', '-ownership', '-d', 'ownership', '-check']

fn syncview_check_fixture(root string, name string, source string) os.Result {
	path := os.join_path(root, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	return os.exec([@VEXE, ...syncview_check_flags, path])
}

fn test_syncview_ownership_thread_boundaries() {
	root := os.join_path(os.vtmp_dir(), 'syncview_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }

	accepted := syncview_check_fixture(root, 'accepted', 'module main

import sync.arc
import sync.syncview

@[no_sync]
struct NonSync {
mut:
	x int
}

fn inspect(view shared syncview.SyncView[NonSync]) {
	rlock view {
		_ := 0
	}
}

fn mutate(view shared syncview.SyncView[NonSync]) {
	lock view {
		syncview.as_mut(mut view).x++
	}
}

fn take_arc(a arc.Arc[syncview.SyncView[NonSync]]) {
	_ := a.strong_count()
}

fn send_view(ch chan syncview.SyncView[NonSync]) {
	ch <- syncview.new(NonSync{x: 3})
}

fn main() {
	mut view := syncview.new(NonSync{x: 1})
	syncview.as_mut(mut view).x = 2
	assert syncview.as_mut(mut view).x == 2
	shared shared_view := syncview.new(NonSync{x: 1})
	reader := spawn inspect(shared shared_view)
	writer := spawn mutate(shared shared_view)
	reader.wait()
	writer.wait()
	ch := chan syncview.SyncView[NonSync]{cap: 1}
	send_view(ch)
	mut from_ch := <-ch
	assert syncview.as_mut(mut from_ch).x == 3
	a := arc.new(syncview.new(NonSync{x: 4}))
	handle := spawn take_arc(a.clone())
	handle.wait()
}
')
	assert accepted.exit_code == 0, accepted.output

	immutable_receiver := syncview_check_fixture(root, 'immutable_receiver', 'module main

import sync.syncview

@[no_sync]
struct NonSync {
	x int
}

fn peek(view &syncview.SyncView[NonSync]) {
	_ := syncview.as_mut(mut view)
}

fn main() {
	mut view := syncview.new(NonSync{x: 1})
	peek(&view)
}
')
	assert immutable_receiver.exit_code != 0, immutable_receiver.output
	assert immutable_receiver.output.contains('`view` is immutable, declare it with `mut`')
		|| immutable_receiver.output.contains('parameter `view` is `mut`'), immutable_receiver.output

	shared_rlock := syncview_check_fixture(root, 'shared_rlock', 'module main

import sync.syncview

@[no_sync]
struct NonSync {
mut:
	x int
}

fn peek(view shared syncview.SyncView[NonSync]) {
	rlock view {
		_ := syncview.as_mut(mut view)
	}
}

fn main() {
	shared view := syncview.new(NonSync{x: 1})
	handle := spawn peek(shared view)
	handle.wait()
}
')
	assert shared_rlock.exit_code != 0, shared_rlock.output
	assert shared_rlock.output.contains('`view` is immutable, declare it with `mut`'), shared_rlock.output
	assert !shared_rlock.output.contains('rlock requires Sync'), shared_rlock.output

	user_defined := syncview_check_fixture(root, 'user_defined', 'module main

@[no_sync]
struct NonSync {
	x int
}

struct SyncView[T] {
	value T
}

fn main() {
	shared view := SyncView[NonSync]{value: NonSync{}}
	rlock view {
		_ := 0
	}
}
')
	assert user_defined.exit_code != 0, user_defined.output
	assert user_defined.output.contains('rlock requires Sync'), user_defined.output

	no_send_payload := syncview_check_fixture(root, 'no_send_payload', 'module main

import sync.syncview

@[no_send]
struct Local {
	x int
}

fn accept(view syncview.SyncView[Local]) {
	println("ok")
}

fn main() {
	view := syncview.new(Local{x: 1})
	spawn accept(view)
}
')
	assert no_send_payload.exit_code != 0, no_send_payload.output
	assert no_send_payload.output.contains('spawn argument requires Send:'), no_send_payload.output
}

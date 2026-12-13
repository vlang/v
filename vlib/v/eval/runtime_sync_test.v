module eval

fn test_eval_mutex_preserves_alias_state_and_reinitialization() {
	mut e := create()
	e.run_text('import sync
fn main() {
	mut mutex := sync.new_mutex()
	mut alias := mutex
	assert mutex.try_lock()
	assert !alias.try_lock()
	alias.unlock()
	mutex.lock()
	mutex.unlock()
	mutex.destroy()
	alias.init()
	assert mutex.try_lock()
	mutex.unlock()
	mutex.destroy()
}
') or { panic(err) }
}

fn test_eval_rwmutex_counts_readers_and_excludes_writers() {
	mut e := create()
	e.run_text('import sync
fn main() {
	mut mutex := sync.new_rwmutex()
	mutex.rlock()
	assert mutex.try_rlock()
	assert !mutex.try_wlock()
	mutex.runlock()
	assert !mutex.try_wlock()
	mutex.runlock()
	assert mutex.try_wlock()
	assert !mutex.try_rlock()
	assert !mutex.try_wlock()
	mutex.unlock()
	assert mutex.try_rlock()
	mutex.runlock()
	mutex.destroy()
}
') or { panic(err) }
}

fn test_eval_mutex_literals_and_struct_field_receivers() {
	mut e := create()
	e.run_text('import sync
struct Holder { mut: mu sync.Mutex = sync.Mutex{} }
fn main() {
	mut holder := Holder{}
	holder.mu.init()
	holder.mu.lock()
	assert !holder.mu.try_lock()
	holder.mu.unlock()
	holder.mu.destroy()
	mut readers := sync.RwMutex{}
	readers.rlock()
	assert !readers.try_wlock()
	readers.runlock()
	readers.destroy()
}
') or { panic(err) }
}

fn test_eval_blocking_locks_fail_instead_of_claiming_to_synchronize() {
	for source in [
		'import sync\nfn main() { mut m := sync.new_mutex(); m.lock(); m.lock() }',
		'import sync\nfn main() { mut m := sync.new_rwmutex(); m.rlock(); m.lock() }',
		'import sync\nfn main() { mut m := sync.new_rwmutex(); m.lock(); m.rlock() }',
	] {
		mut e := create()
		mut failed := false
		e.run_text(source) or {
			assert err.msg().contains('would block in the serial evaluator'), err.msg()
			failed = true
		}
		assert failed
	}
}

fn test_eval_destroyed_and_unbalanced_locks_are_rejected() {
	for source in [
		'import sync\nfn main() { mut m := sync.new_mutex(); m.unlock() }',
		'import sync\nfn main() { mut m := sync.new_mutex(); m.lock(); m.destroy() }',
		'import sync\nfn main() { mut m := sync.new_mutex(); m.destroy(); m.lock() }',
		'import sync\nfn main() { mut m := sync.new_rwmutex(); m.runlock() }',
	] {
		mut e := create()
		mut failed := false
		e.run_text(source) or {
			assert err.msg().starts_with('v.eval:'), err.msg()
			failed = true
		}
		assert failed
	}
}

fn test_eval_sync_adapters_remain_unavailable_to_comptime() {
	mut e := create()
	e.comptime_mode = true
	e.maybe_call_runtime_sync_builtin('sync', 'new_mutex', []) or {
		assert err.msg().contains('not available at compile time')
		return
	}
	assert false
}

fn test_eval_semaphore_counts_and_zero_timeout_match_native_operations() {
	mut e := create()
	e.run_text('import sync
fn main() {
	mut semaphore := sync.new_semaphore_init(u32(2))
	mut alias := semaphore
	semaphore.wait()
	assert alias.try_wait()
	assert !semaphore.try_wait()
	assert !semaphore.timed_wait(0)
	alias.post()
	assert semaphore.timed_wait(1000)
	assert !semaphore.try_wait()
	semaphore.destroy()
	semaphore.init(u32(1))
	semaphore.wait()
	semaphore.destroy()
	mut literal := sync.Semaphore{}
	literal.init(u32(0))
	literal.post()
	assert literal.try_wait()
	literal.destroy()
	mut empty := sync.new_semaphore()
	assert !empty.try_wait()
	empty.destroy()
}
') or { panic(err) }
}

fn test_eval_semaphore_cannot_block_or_use_destroyed_state() {
	for source in [
		'import sync\nfn main() { mut s := sync.new_semaphore(); s.wait() }',
		'import sync\nfn main() { mut s := sync.new_semaphore(); s.timed_wait(1) }',
		'import sync\nfn main() { mut s := sync.new_semaphore(); s.destroy(); s.post() }',
	] {
		mut e := create()
		mut failed := false
		e.run_text(source) or {
			assert err.msg().contains('serial evaluator') || err.msg().contains('destroyed semaphore'), err.msg()
			failed = true
		}
		assert failed
	}
}

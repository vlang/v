module eval

import v.flat

struct RuntimeSyncMethod {
	found  bool
	result MethodCallResult
}

// The evaluator executes one thread. Preserve lock state without allocating
// native pthread objects, and reject an operation that would need another thread.
fn (mut e Eval) maybe_call_runtime_sync_builtin(module_name string, fn_name string, args []Value) !MaybeValue {
	if module_name != 'sync' || fn_name !in ['new_mutex', 'new_rwmutex', 'new_semaphore',
		'new_semaphore_init'] {
		return MaybeValue{}
	}
	if e.comptime_mode { return error('vmeta: synchronization is not available at compile time') }
	if args.len != if fn_name == 'new_semaphore_init' { 1 } else { 0 } {
		return error('v.eval: invalid argument count for sync.${fn_name}')
	}
	typ := flat.source_type_id(match fn_name {
		'new_mutex' { 'sync.Mutex' }
		'new_rwmutex' { 'sync.RwMutex' }
		else { 'sync.Semaphore' }
	})
	mut value := e.zero_struct_value(typ, [])!
	if fn_name in ['new_semaphore', 'new_semaphore_init'] {
		count := if args.len == 1 { e.value_as_int(args[0])! } else { i64(0) }
		if count < 0 || count > 4294967295 {
			return error('v.eval: semaphore count is out of range')
		}
		runtime_sync_set_semaphore_state(mut value, count, false)
	} else {
		runtime_sync_set_state(mut value, false, 0, false)
	}
	return runtime_os_value(Value(ReferenceValue{
		type_name: flat.source_type_composition_one(.pointer, typ)
		cell:      &ReferenceCell{ value: value }
	}))
}

fn runtime_sync_set_state(mut value StructValue, locked bool, readers i64, destroyed bool) {
	value.fields['__eval_sync_locked'] = Value(locked)
	value.fields['__eval_sync_readers'] = Value(readers)
	value.fields['__eval_sync_destroyed'] = Value(destroyed)
	if value.type_name == flat.source_type_id('sync.RwMutex') {
		value.fields['inited'] = Value(EnumValue{
			type_name: flat.source_type_u32
			value:     if destroyed {
				0
			} else {
				2
			}
		})
	}
}

fn (e &Eval) maybe_call_runtime_sync_method(receiver StructValue, method_name string, args []Value) !RuntimeSyncMethod {
	if receiver.type_name == flat.source_type_id('sync.Semaphore') {
		return e.runtime_sync_semaphore_method(receiver, method_name, args)
	}
	if receiver.type_name !in [flat.source_type_id('sync.Mutex'), flat.source_type_id('sync.RwMutex')] {
		return RuntimeSyncMethod{}
	}
	rw := receiver.type_name == flat.source_type_id('sync.RwMutex')
	if method_name !in ['init', 'destroy', 'lock', 'unlock']
		&& !(rw && method_name in ['rlock', 'runlock', 'try_rlock', 'try_wlock'])
		&& !(!rw && method_name == 'try_lock') {
		return RuntimeSyncMethod{}
	}
	if e.comptime_mode { return error('vmeta: synchronization is not available at compile time') }
	name := flat.source_type_name(receiver.type_name)
	if args.len != 0 { return error('v.eval: ${name}.${method_name} expects no arguments') }
	mut locked := e.value_as_bool(receiver.fields['__eval_sync_locked'] or { Value(false) })!
	mut readers := e.value_as_int(receiver.fields['__eval_sync_readers'] or { Value(i64(0)) })!
	mut destroyed := e.value_as_bool(receiver.fields['__eval_sync_destroyed'] or { Value(false) })!
	if destroyed && method_name != 'init' {
		return error('v.eval: ${name}.${method_name} called on a destroyed lock')
	}
	mut result := void_value()
	match method_name {
		'init' {
			if locked || readers > 0 { return error('v.eval: cannot initialize a held ${name}') }
			destroyed = false
		}
		'destroy' {
			if locked || readers > 0 { return error('v.eval: cannot destroy a held ${name}') }
			destroyed = true
		}
		'lock' {
			if locked || readers > 0 {
				return error('v.eval: ${name}.lock would block in the serial evaluator')
			}
			locked = true
		}
		'try_lock', 'try_wlock' {
			acquired := !locked && readers == 0
			if acquired { locked = true }
			result = Value(acquired)
		}
		'unlock' {
			if !locked { return error('v.eval: ${name}.unlock called without a write lock') }
			locked = false
		}
		'rlock', 'try_rlock' {
			if locked {
				if method_name == 'rlock' {
					return error('v.eval: ${name}.rlock would block in the serial evaluator')
				}
				result = Value(false)
			} else {
				if readers == 9223372036854775807 {
					return error('v.eval: reader lock count overflow')
				}
				readers++
				if method_name == 'try_rlock' { result = Value(true) }
			}
		}
		'runlock' {
			if readers == 0 { return error('v.eval: ${name}.runlock called without a read lock') }
			readers--
		}
		else {}
	}
	mut updated := receiver
	updated.fields = receiver.fields.clone()
	runtime_sync_set_state(mut updated, locked, readers, destroyed)
	return RuntimeSyncMethod{
		found:  true
		result: MethodCallResult{ value: result, receiver: updated, receiver_changed: true }
	}
}

fn runtime_sync_set_semaphore_state(mut value StructValue, count i64, destroyed bool) {
	value.fields['__eval_sync_count'] = Value(count)
	value.fields['__eval_sync_destroyed'] = Value(destroyed)
	value.fields['count'] = Value(EnumValue{ type_name: flat.source_type_u32, value: count })
}

fn (e &Eval) runtime_sync_semaphore_method(receiver StructValue, method_name string, args []Value) !RuntimeSyncMethod {
	if method_name !in ['init', 'post', 'wait', 'try_wait', 'timed_wait', 'destroy'] {
		return RuntimeSyncMethod{}
	}
	if e.comptime_mode { return error('vmeta: synchronization is not available at compile time') }
	if args.len != if method_name in ['init', 'timed_wait'] { 1 } else { 0 } {
		return error('v.eval: invalid argument count for sync.Semaphore.${method_name}')
	}
	mut count := e.value_as_int(receiver.fields['__eval_sync_count'] or { Value(i64(0)) })!
	mut destroyed := e.value_as_bool(receiver.fields['__eval_sync_destroyed'] or { Value(false) })!
	if destroyed && method_name != 'init' {
		return error('v.eval: sync.Semaphore.${method_name} called on a destroyed semaphore')
	}
	mut result := void_value()
	match method_name {
		'init' {
			count = e.value_as_int(args[0])!
			if count < 0 || count > 4294967295 {
				return error('v.eval: semaphore count is out of range')
			}
			destroyed = false
		}
		'post' {
			if count == 4294967295 { return error('v.eval: semaphore count overflow') }
			count++
		}
		'wait', 'try_wait', 'timed_wait' {
			if count > 0 {
				count--
				if method_name != 'wait' { result = Value(true) }
			} else {
				if method_name == 'wait' {
					return error('v.eval: sync.Semaphore.wait would block in the serial evaluator')
				}
				if method_name == 'timed_wait' && e.value_as_int(args[0])! > 0 {
					return error('v.eval: sync.Semaphore.timed_wait cannot wait for another thread in the serial evaluator')
				}
				result = Value(false)
			}
		}
		'destroy' { destroyed = true }
		else {}
	}
	mut updated := receiver
	updated.fields = receiver.fields.clone()
	runtime_sync_set_semaphore_state(mut updated, count, destroyed)
	return RuntimeSyncMethod{
		found:  true
		result: MethodCallResult{ value: result, receiver: updated, receiver_changed: true }
	}
}

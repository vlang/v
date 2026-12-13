module eval

import v.flat

// Interpreted programs execute serially. Atomic operations still need their usual
// read/modify/write and compare-exchange semantics on evaluator-owned storage.
fn (mut e Eval) maybe_call_atomic_builtin(fn_name string, args []Value) !MaybeValue {
	if fn_name in ['atomic_thread_fence', 'atomic_signal_fence'] {
		return MaybeValue{ found: true, value: void_value() }
	}
	if !fn_name.starts_with('atomic_') { return MaybeValue{} }
	width := fn_name.all_after_last('_')
	if width !in ['byte', 'u16', 'u32', 'u64', 'ptr'] { return MaybeValue{} }
	op := fn_name.all_before_last('_').all_after('atomic_')
	if op !in ['load', 'store', 'exchange', 'fetch_add', 'fetch_sub', 'fetch_or', 'fetch_and',
		'fetch_xor', 'compare_exchange_strong', 'compare_exchange_weak'] {
		return MaybeValue{}
	}
	expected_args := if op.starts_with('compare_exchange') {
		3
	} else if op == 'load' {
		1
	} else {
		2
	}
	if args.len != expected_args || args[0] !is ReferenceValue {
		return error('v.eval: C.${fn_name} expects ${expected_args} arguments starting with a pointer')
	}
	if e.comptime_mode {
		return error('vmeta: pointer operations are not available at compile time')
	}
	typ := match width {
		'byte' { flat.source_type_u8 }
		'u16' { flat.source_type_u16 }
		'u32' { flat.source_type_u32 }
		'u64' { flat.source_type_u64 }
		else { flat.source_type_voidptr }
	}
	reference := e.atomic_storage_reference(args[0] as ReferenceValue, typ)!
	if op == 'store' {
		// A store does not read the old contents, which may not yet contain a valid pointer.
		next := if width == 'ptr' {
			e.cast_reference(args[1], flat.source_type_voidptr)!
		} else {
			Value(e.comptime_integer_cast(e.value_as_int(args[1])!, typ))
		}
		e.reference_write(reference, next)!
		return MaybeValue{ found: true, value: void_value() }
	}
	old := e.reference_read(reference)!
	old_value := if width == 'ptr' {
		e.cast_reference(old, flat.source_type_voidptr)!
	} else {
		Value(e.comptime_integer_cast(e.value_as_int(old)!, typ))
	}
	if op == 'load' { return MaybeValue{ found: true, value: old_value } }
	if op.starts_with('compare_exchange') {
		if args[1] !is ReferenceValue {
			return error('v.eval: C.${fn_name} expects an expected-value pointer')
		}
		expected := e.atomic_storage_reference(args[1] as ReferenceValue, typ)!
		expected_value := e.reference_read(expected)!
		matches := if width == 'ptr' {
			e.value_eq(old_value, e.cast_reference(expected_value, flat.source_type_voidptr)!)
		} else {
			e.value_as_int(old_value)! == e.comptime_integer_cast(e.value_as_int(expected_value)!, typ)
		}
		if matches {
			e.reference_write(reference, args[2])!
		} else {
			e.reference_write(expected, old_value)!
		}
		return MaybeValue{ found: true, value: Value(matches) }
	}
	mut next := args[1]
	if op.starts_with('fetch_') {
		lhs := u64(e.value_as_int(old_value)!)
		rhs := u64(e.value_as_int(next)!)
		result := match op {
			'fetch_add' { lhs + rhs }
			'fetch_sub' { lhs - rhs }
			'fetch_or' { lhs | rhs }
			'fetch_and' { lhs & rhs }
			else { lhs ^ rhs }
		}
		next = Value(e.comptime_integer_cast(i64(result), typ))
	} else if width != 'ptr' {
		next = Value(e.comptime_integer_cast(e.value_as_int(next)!, typ))
	}
	e.reference_write(reference, next)!
	return MaybeValue{ found: true, value: old_value }
}

fn (e &Eval) atomic_storage_reference(reference ReferenceValue, typ u32) !ReferenceValue {
	if !isnil(reference.allocation) {
		// C atomic helpers choose their access width independently of the pointer's cast.
		address := e.memory_flat_reference(reference)!
		return ReferenceValue{
			...address
			type_name:    flat.source_type_composition_one(.pointer, typ)
			storage_type: 0
		}
	}
	if e.sizeof_type_name(e.reference_pointee_type(reference)) != e.sizeof_type_name(typ) {
		return reference_error('v.eval: atomic access width does not match managed storage')
	}
	return reference
}

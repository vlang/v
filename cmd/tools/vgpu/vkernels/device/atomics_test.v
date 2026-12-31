module device

fn binding_for(name string) u32 {
	return atomic_binding(name.bytes(), Token{0, u32(name.len), u32(Kind.name)})
}

fn test_atomic_width_and_operation() {
	for i, suffix in ['byte', 'u16', 'u32', 'u64', 'ptr'] {
		size := if i == 4 { u32(0xc0000000) | atom_pointer } else { u32(i) << 30 }
		for op, id in {
			'load':                    atom_load
			'store':                   atom_store
			'exchange':                atom_swap
			'fetch_add':               atom_add
			'fetch_sub':               atom_sub
			'compare_exchange_weak':   atom_cas
			'compare_exchange_strong': atom_cas
		} {
			assert binding_for('atomic_${op}_${suffix}') == size | id
		}
	}
	for name in ['atomic_load', 'atomic_store_u8', 'atomic_compare_exchange_ptr', 'load_u16',
		'atomic_fetch_add_ptr_extra', ''] {
		assert binding_for(name) == 0
	}
}

fn test_arm64_atomic_emit() {
	mut a := ArrayCode{ code: []u32{len: 11}, limit: 11 }
	emit_atomic(mut a, binding_for('atomic_compare_exchange_strong_ptr'))
	assert a.err == 0
	assert a.code == [u32(0xf9400024), 0xc85ffc03, 0xeb04007f, 0x540000a1, 0xc805fc02, 0x35ffff85,
		0x52800020, 0x14000004, 0xd5033f5f, 0xf9000023, 0x52800000]
	a.pc = 0
	for name in ['atomic_load_byte', 'atomic_store_u16', 'atomic_fetch_sub_u32', 'atomic_thread_fence',
		'cpu_relax'] {
		emit_atomic(mut a, binding_for(name))
	}
	assert a.code[..9] == [u32(0x08dffc00), 0x489ffc01, 0x885ffc03, 0xcb010062, 0x8805fc02, 0x35ffffa5,
		0xaa0303e0, 0xd5033bbf, 0xd503203f]
	a.limit = 9
	emit_atomic(mut a, binding_for('atomic_fetch_add_u64'))
	assert a.err == 11
	assert a.pc == 9
	assert a.relocs == 0
}

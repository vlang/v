module types

fn test_integer_width_storage_and_interner() {
	mut table := new_type_interner()
	for bits, bytes in {
		1:     1
		7:     1
		9:     2
		24:    4
		33:    8
		65:    16
		129:   24
		256:   32
		257:   40
		65535: 8192
	} {
		for props in [Properties.integer, Properties.integer | .unsigned] {
			p := Primitive{ props: props, size: u16(bits) }
			assert p.storage_bytes() == bytes
			assert p.is_custom_integer()
			value := Type(p)
			id, got := table.intern_locked(value, semantic_type_hash(value))
			table.remember_canonical_type(value, table.entries[int(id)])
			assert *got == value
			assert *table.recent_canonical_type(value).typ == value
		}
	}
}

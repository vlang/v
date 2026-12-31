// vtest build: !windows && !musl?
module pg

import net.conv
import orm

fn test_unsigned_orm_parameters_preserve_positive_values() {
	assert pg_type_from_v(orm.type_idx['u16'])! == 'INT'
	assert pg_type_from_v(orm.type_idx['u32'])! == 'BIGINT'
	assert pg_type_from_v(orm.type_idx['u64'])! == 'NUMERIC(20,0)'
	mut types := []u32{}
	mut vals := []&char{}
	mut lens := []i32{}
	mut formats := []i32{}
	for value in [orm.Primitive(u16(40000)), orm.Primitive(u32(4294967295)),
		orm.Primitive(u64(max_u64))] {
		pg_stmt_match(mut types, mut vals, mut lens, mut formats, value)
	}
	assert types == [u32(Oid.t_int4), u32(Oid.t_int8), u32(Oid.t_numeric)]
	assert lens == [i32(4), 8, 20]
	assert formats == [i32(1), 1, 0]
	// Inspect the buffers passed to libpq according to the parameter formats above.
	unsafe {
		assert conv.ntoh32(*&u32(vals[0])) == 40000
		assert conv.ntoh64(*&u64(vals[1])) == 4294967295
		assert cstring_to_vstring(vals[2]) == '18446744073709551615'
	}
}

fn test_unsigned_orm_decodes_new_and_legacy_columns() {
	for raw in ['40000', '-25536'] {
		value := val_to_primitive(raw, orm.type_idx['u16'])!
		assert (value as u16) == 40000
	}
	for raw in ['4294967295', '-1'] {
		value := val_to_primitive(raw, orm.type_idx['u32'])!
		assert (value as u32) == 4294967295
	}
	for raw in ['18446744073709551615', '-1'] {
		value := val_to_primitive(raw, orm.type_idx['u64'])!
		assert (value as u64) == max_u64
	}
}

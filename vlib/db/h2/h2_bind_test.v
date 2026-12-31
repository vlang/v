// vtest build: !musl? && !self_ubuntu_musl_ci? // needs a JDK's jni.h
module h2

import orm

fn test_h2_bind_preserves_string_params() {
	mut params := []string{}
	mut nulls := []bool{}
	mut types := []i64{}
	bind_primitive('00123', mut params, mut nulls, mut types)
	bind_primitive('+7', mut params, mut nulls, mut types)
	bind_primitive(' 3', mut params, mut nulls, mut types)
	assert params == ['00123', '+7', ' 3'], params.str()
	assert nulls == [false, false, false]
	assert types == [h2_param_string, h2_param_string, h2_param_string], types.str()
}

fn test_h2_bind_marks_numerics_with_int_type() {
	mut params := []string{}
	mut nulls := []bool{}
	mut types := []i64{}
	bind_primitive(7, mut params, mut nulls, mut types)
	bind_primitive(i64(1234567890123), mut params, mut nulls, mut types)
	bind_primitive(1.5, mut params, mut nulls, mut types)
	assert params[0] == '7'
	assert params[1] == '1234567890123'
	assert types[0] == h2_param_int
	assert types[1] == h2_param_int
	assert types[2] == h2_param_float
	assert nulls == [false, false, false]
}

fn test_h2_bind_bool_as_one_zero() {
	mut params := []string{}
	mut nulls := []bool{}
	mut types := []i64{}
	bind_primitive(true, mut params, mut nulls, mut types)
	bind_primitive(false, mut params, mut nulls, mut types)
	assert params == ['1', '0'], params.str()
	assert types == [h2_param_int, h2_param_int]
}

fn test_h2_bind_keeps_u64_above_the_signed_range_as_int_text() {
	// The C binder must see the full value and refuse it; it must never be
	// silently saturated to the signed maximum.
	mut params := []string{}
	mut nulls := []bool{}
	mut types := []i64{}
	bind_primitive(u64(18446744073709551615), mut params, mut nulls, mut types)
	assert params == ['18446744073709551615'], params.str()
	assert types == [h2_param_int]
}

fn test_h2_parse_long_param_rejects_values_above_the_signed_range() {
	mut v := i64(0)
	assert C.h2_parse_long_param(c'42', &v) == 1
	assert v == 42
	assert C.h2_parse_long_param(c'9223372036854775807', &v) == 1
	assert v == i64(9223372036854775807)
	assert C.h2_parse_long_param(c'9223372036854775808', &v) == 0
	assert C.h2_parse_long_param(c'18446744073709551615', &v) == 0
	assert C.h2_parse_long_param(c'', &v) == 0
}

fn test_h2_execute_uses_correct_overload() {
	db := H2Connection{
		state: &H2State{}
	}
	_ = db.execute('SELECT 1') or {
		assert err.msg().contains('closed'), err.msg()
		return
	}
	assert false, 'expected closed connection error'
}

fn test_create_statements_keep_quoted_semicolons() {
	fields := [
		orm.TableField{
			name:  'id'
			typ:   typeof[int]().idx
			attrs: [VAttribute{ name: 'primary' }]
		},
		orm.TableField{
			name:  'note'
			typ:   typeof[string]().idx
			attrs: [
				VAttribute{ name: 'sql', has_arg: true, arg: 'a;b', kind: .string },
				VAttribute{ name: 'default', has_arg: true, arg: '`x; y`', kind: .string },
				VAttribute{ name: 'index' },
			]
		},
	]
	statements := create_statements(orm.Table{ name: 'notes' }, fields)!
	assert statements == [
		'CREATE TABLE IF NOT EXISTS "notes" ("id" BIGINT NOT NULL, "a;b" VARCHAR DEFAULT \'x; y\' NOT NULL, PRIMARY KEY("id"));',
		'CREATE INDEX IF NOT EXISTS "idx_notes" ON "notes" ("a;b");',
	]
}

module h2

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

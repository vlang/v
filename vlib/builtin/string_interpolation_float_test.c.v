// vtest vflags: -gc vgc
import math

fn test_fixed_precision_float_interpolation() {
	a := 10.3
	b := 0.123456
	c := 200.25
	d := 7.0
	assert 'rect|${a:.1f}|${b:.1f}|${c:.1f}|${d:.1f}|${a:.4f}|${b:.4f}|${c:.4f}|${d:.4f}|${a:.1f}|${b:.1f}' == 'rect|10.3|0.1|200.3|7.0|10.3000|0.1235|200.2500|7.0000|10.3|0.1'
	assert '${f32(a):.1f}|${f32(b):.4f}' == '10.3|0.1235'
	negative := -0.125
	assert '${negative:+010.2f}|${negative:-8.2f}' == '-000000.13|-0.13   '
	negative_zero := math.f64_from_bits(u64(1) << 63)
	assert '${negative_zero:.3f}' == '-0.000'
	rounded := 999.5
	assert '${rounded:.0f}' == '1000'
	exact := 0.1
	assert '${exact:.20f}' == '0.10000000000000000000'
}

fn test_fixed_precision_float_interpolation_without_rounding() {
	// These values already fit in the precision, so no digit may change.
	whole := 8068285150000.0
	assert '${whole:.3f}' == '8068285150000.000'
	assert '${whole:20.3f}|${whole:-20.3f}|' == '   8068285150000.000|8068285150000.000   |'
	odd := 6157934977475107.0 // an odd integer above 2^52
	assert '${odd:.0f}' == '6157934977475107'
	tenth := -330494.9
	assert '${tenth:.10f}' == '-330494.9000000000'
	assert '${tenth:.10}' == '-330494.9'
	width, precision := 0, 6
	runtime := -8532780058.99
	assert '${runtime:(width).(precision)f}' == '-8532780058.990000'
	tiny := 9.595207219134285e-86
	assert '${tiny:.130f}' == '0.' + '0'.repeat(85) + '9595207219134285' + '0'.repeat(29)
	// Values that need rounding still round half away from zero.
	assert '${2.675:.2f}|${0.125:.2f}|${-2.5:.0f}|${whole + 0.0625:.1f}' == '2.67|0.13|-3|8068285150000.1'
}

fn test_fixed_precision_float_interpolation_rounds_the_digits_not_the_value() {
	// Adding the rounding term to these values moved them by one ulp, past the next digit.
	a := 406764.17720767204
	b := -195027.14311008784
	assert '${a:.10f}|${b:.10f}|${a:-18.10f}|' == '406764.1772076720|-195027.1431100878|406764.1772076720 |'
}

fn test_fixed_precision_interpolation_allocation_budget() {
	$if vgc ? {
		a := 10.3
		b := 0.123456
		c := 200.25
		d := 7.0
		mut length := 0
		before := gc_heap_usage().total_bytes
		for _ in 0 .. 1000 {
			s := 'rect|${a:.1f}|${b:.1f}|${c:.1f}|${d:.1f}|${a:.4f}|${b:.4f}|${c:.4f}|${d:.4f}|${a:.1f}|${b:.1f}'
			length += s.len
		}
		after := gc_heap_usage().total_bytes
		assert length == 63000
		// Allow the result and builder storage, while rejecting per-hole temporary strings.
		assert after - before <= 1000 * 256
	}
}

fn test_str_intp_fixed_float_builder_path() {
	data := [StrIntpData{
		str: 'exact|'
		fmt: get_str_intp_u32_format(.si_f64, 0, 20, false, false, ` `, 0, false)
		d:   StrIntpMem{ d_f64: 0.1 }
	}, StrIntpData{
		str: '|'
		fmt: get_str_intp_u32_format(.si_f64, 0, 2, false, false, ` `, 0, true)
		d:   StrIntpMem{ d_f64: math.inf(1) }
	}]
	assert str_intp(data.len, &data[0]) == 'exact|0.10000000000000000555|+INF'
}

fn next_interpolated_float(mut calls []int) f64 {
	calls[0]++
	return f64(calls[0]) + 0.25
}

fn test_float_interpolation_buffers_preserve_evaluation_order() {
	mut calls := [0]
	assert '${next_interpolated_float(mut calls):.1f}|${next_interpolated_float(mut calls):.2f}|${next_interpolated_float(mut calls):.0f}' == '1.3|2.25|3'
	assert calls[0] == 3
}

fn generic_fixed_float[T](value T) string {
	return 'value|${value:.2f}'
}

fn test_generic_fixed_float_interpolation_keeps_conversion_helpers() {
	assert generic_fixed_float(1.25) == 'value|1.25'
	assert generic_fixed_float(f32(2.5)) == 'value|2.50'
}

fn test_fixed_precision_interpolation_rounds_exact_halfway_candidates() {
	below := 5e-7
	assert '${below:.6f}|${-below:.6f}' == '0.000000|-0.000000'
	assert '${0.285:.2f}|${0.125:.2f}|${1.25:.1f}' == '0.28|0.13|1.3'
	above := math.f64_from_bits(math.f64_bits(below) + 1)
	assert '${above:.6f}' == '0.000001'
	assert '${below:10.6f}' == '  0.000000'
}

fn test_fixed_precision_interpolation_rounds_beyond_buffer_limit() {
	above := 5e-131
	below := math.f64_from_bits(math.f64_bits(above) - 1)
	assert '${above:.130f}' == '0.' + '0'.repeat(129) + '1'
	assert '${below:.130f}' == '0.' + '0'.repeat(130)
	assert '${9.999e-128:.127f}' == '0.' + '0'.repeat(126) + '1'
}

module canvas

import math

fn test_luma_conversion_round_trips() {
	for gamma in [f32(0), 1, 2.2] {
		for v in [f32(0), 0.02, 0.25, 0.5, 0.75, 1] {
			luma := to_luma(gamma, v)
			assert math.abs(from_luma(gamma, luma) - v) < f32(1e-5), 'gamma ${gamma}, value ${v}'
		}
	}
}

fn test_luma_endpoints_and_branches() {
	for gamma in [f32(0), 1, 2.2] {
		assert to_luma(gamma, 0) == 0
		assert math.abs(to_luma(gamma, 1) - 1) < f32(1e-5)
		assert from_luma(gamma, 0) == 0
		assert math.abs(from_luma(gamma, 1) - 1) < f32(1e-5)
	}
	// The sRGB curve is linear near black.
	assert to_luma(0, 0.02) == f32(0.02) / f32(12.92)
	assert from_luma(0, 0.001) == f32(0.001) * f32(12.92)
	// A gamma of 1 is the identity.
	assert to_luma(1, 0.3) == 0.3
	assert from_luma(1, 0.3) == 0.3
	// A gamma of 2 squares.
	assert to_luma(2, 0.5) == 0.25
	assert from_luma(2, 0.25) == 0.5
}

fn test_apply_contrast_keeps_the_endpoints() {
	assert apply_contrast(0, 0.5) == 0
	assert apply_contrast(1, 0.5) == 1
	assert apply_contrast(0.5, 0) == 0.5
	// More contrast pushes a mid value away from its own value.
	assert apply_contrast(0.5, 1) == 0.75
	assert apply_contrast(0.5, 0.5) == 0.625
}

fn test_float_round2int_rounds_half_up() {
	assert float_round2int(2.4) == 2
	assert float_round2int(2.5) == 3
	assert float_round2int(2.6) == 3
	assert float_round2int(-2.5) == -2
	assert float_round2int(0) == 0
}

fn test_mask_gamma_tables_are_correcting_luts() {
	g := new_mask_gamma(0.5, 0)
	assert g.tables.len == lum_tables * 256
	for i in 0 .. lum_tables {
		table := g.tables[i * 256..i * 256 + 256]
		// Every correcting table maps full transparent to 0 and full opaque
		// to 255.
		assert table[0] == 0, 'table ${i}'
		assert table[255] == 255, 'table ${i}'
	}
	// The table for a luminance selects by its green channel bits.
	black_table := g.green_table(0xff000000)
	assert black_table == g.tables[0..256]
	white_table := g.green_table(0xffffffff)
	assert white_table == g.tables[7 * 256..7 * 256 + 256]
	// The black correcting LUT is non-decreasing.
	for i in 1 .. 256 {
		assert black_table[i] >= black_table[i - 1]
	}
	// A linear MaskGamma has no tables.
	empty := MaskGamma{}
	assert empty.green_table(0xffffffff).len == 0
}

fn test_canonical_color_keeps_three_bits_per_channel() {
	assert canonical_color(0xffffffff) == 0xffffffff
	assert canonical_color(0xff000000) == 0xff000000
	// The alpha channel is dropped and each channel keeps its top 3 bits,
	// replicated into 8 bits.
	assert canonical_color(0x12abcdef) == 0xffb6dbff
	assert canonical_color(0xff808080) == 0xff929292
}

fn test_scale255_3_replicates_the_top_bits() {
	assert scale255_3(0) == 0
	assert scale255_3(4) == 146
	assert scale255_3(7) == 255
}

fn test_compute_luminance_uses_bt709_weights() {
	assert compute_luminance(255, 255, 255) == 255
	assert compute_luminance(0, 0, 0) == 0
	assert compute_luminance(255, 0, 0) == 53
	assert compute_luminance(0, 255, 0) == 182
	assert compute_luminance(0, 0, 255) == 18
}

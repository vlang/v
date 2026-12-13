import image.color
import math

fn close(a f64, b f64) bool {
	return math.abs(a - b) < 1e-6
}

fn test_linear_srgb_to_oklab_matches_reference_values() {
	// Reference values from https://bottosson.github.io/posts/oklab/#table-of-example-xyz-and-oklab-pairs
	// expressed in linear sRGB.
	l, a, b := color.linear_srgb_to_oklab(1, 1, 1)
	assert close(l, 1) && close(a, 0) && close(b, 0)
	l2, a2, b2 := color.linear_srgb_to_oklab(0, 0, 0)
	assert l2 == 0 && a2 == 0 && b2 == 0
	rl, ra, rb := color.linear_srgb_to_oklab(1, 0, 0)
	assert math.abs(rl - 0.627955) < 1e-5
	assert math.abs(ra - 0.224863) < 1e-5
	assert math.abs(rb - 0.125846) < 1e-5
}

fn test_oklab_round_trips_including_extended_range() {
	for rgb in [[0.25, 0.5, 0.75], [1.0, 0.0, 0.0], [0.0, 0.0, 1.0], [1.2, -0.1, 0.3]] {
		l, a, b := color.linear_srgb_to_oklab(rgb[0], rgb[1], rgb[2])
		r, g, bb := color.oklab_to_linear_srgb(l, a, b)
		assert close(r, rgb[0]) && close(g, rgb[1]) && close(bb, rgb[2]), '${rgb}'
	}
}

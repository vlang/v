module math

const expm1_accuracy_xs = [f64(0.6440718186550664), 0.122456428252982, -0.657046819815057,
	-0.34657359027997264, 0.692893342481127, 1.0397207708399179, -1.0397207708399179,
	-0.6881127253300482]!
const expm1_accuracy_ys = [f64(0.9042187484372596), 0.1302698711681998, -0.4816200543676057,
	-0.2928932188134525, 0.9994923882706821, 1.8284271247461898, -0.6464466094067262,
	-0.4974764253032898]!

fn test_expm1_reduced_accuracy_and_boundaries() {
	for i, x in expm1_accuracy_xs {
		got := f64_bits(expm1(x))
		ref := f64_bits(expm1_accuracy_ys[i])
		diff := if got >= ref { got - ref } else { ref - got }
		assert diff <= 1
	}
	for tiny in [1e-300, -1e-300, f64_from_bits(u64(1)), f64_from_bits(u64(0x8000000000000001))]! {
		assert f64_bits(expm1(tiny)) == f64_bits(tiny)
	}
	// Branch continuity and saturation
	assert expm1(-40.0) == -1.0
	assert expm1(-745.0) == -1.0
	assert is_inf(expm1(710.0), 1)
	assert expm1(nextafter(ln2_half, inf(-1))) < expm1(nextafter(ln2_half, inf(1)))
	assert expm1(nextafter(ln2_halfx3, inf(-1))) < expm1(nextafter(ln2_halfx3, inf(1)))
	assert expm1(nextafter(-ln2_half, inf(-1))) < expm1(nextafter(-ln2_half, inf(1)))
	assert expm1(nextafter(-ln2_halfx3, inf(-1))) < expm1(nextafter(-ln2_halfx3, inf(1)))
}

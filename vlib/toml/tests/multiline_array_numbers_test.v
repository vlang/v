import math
import toml

fn test_multiline_array_numbers() {
	for nl in ['\n', '\r\n'] {
		doc := toml.parse_text('a = [${nl}1.5,2,3,${nl}1.5e+20, # scale${nl}nan, inf,${nl}[${nl}2.5 ] ,${nl}3.5 ]${nl}1.2 = 4')!
		assert doc.value('a[0]').f64() == 1.5
		assert doc.value('a[1]').int() == 2
		assert doc.value('a[2]').int() == 3
		assert doc.value('a[3]').f64() == 1.5e20
		assert math.is_nan(doc.value('a[4]').f64())
		assert math.is_inf(doc.value('a[5]').f64(), 1)
		assert doc.value('a[6][0]').f64() == 2.5
		assert doc.value('a[7]').f64() == 3.5
		assert doc.value('1.2').int() == 4
	}
}

fn test_inline_numeric_keys_inside_arrays() {
	doc := toml.parse_text('a = [\n{ 1.2 = 4, b = [2.5, 3.5], 3.4 = 5.5 },\n6.5 ]')!
	assert doc.value('a[0].1.2').int() == 4
	assert doc.value('a[0].b[1]').f64() == 3.5
	assert doc.value('a[0].3.4').f64() == 5.5
	assert doc.value('a[1]').f64() == 6.5
}

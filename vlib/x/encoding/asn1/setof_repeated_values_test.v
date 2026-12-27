module asn1

fn test_setof_preserves_repeated_values_in_der() {
	mut values := SetOf.new[Integer]()!
	values.add_element(Integer.from_int(2))!
	values.add_element(Integer.from_int(1))!
	values.add_element(Integer.from_int(1))!
	assert values.fields().len == 3
	assert encode(values)! == [u8(0x31), 9, 2, 1, 1, 2, 1, 1, 2, 1, 2]
}

fn test_setof_rejects_a_different_element_type() {
	mut values := SetOf.new[Integer]()!
	values.add_element(Integer.from_int(1))!
	values.add_element(Boolean.new(true)) or {
		assert values.fields().len == 1
		return
	}
	assert false, 'SET OF INTEGER must reject a boolean'
}

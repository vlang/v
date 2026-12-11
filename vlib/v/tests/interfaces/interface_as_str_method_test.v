interface AsStringAny {}

interface AsStringCustom {
	str() string
}

struct AsStringHolder {
	value AsStringAny
}

struct AsStringRecord {
	label string
}

fn (r &AsStringRecord) str() string {
	return 'record(${r.label})'
}

fn interface_as_key(value AsStringAny) string {
	if value is string {
		return 's:' + (value as string).str()
	}
	if value is int {
		return 'i:' + (value as int).str()
	}
	return '?'
}

fn interface_as_match(value AsStringAny) string {
	return match value {
		string { (value as string).str() }
		else { '?' }
	}
}

fn interface_as_record_through_pointer(value &AsStringAny) string {
	return match value {
		AsStringRecord { (value as AsStringRecord).str() }
		else { '' }
	}
}

fn test_interface_as_string_str() {
	assert interface_as_key(AsStringAny('hi')) == 's:hi'
	assert interface_as_key(AsStringAny('')) == 's:'
	assert interface_as_key(AsStringAny(42)) == 'i:42'
	assert interface_as_key(AsStringAny(true)) == '?'
	value := AsStringAny('hi')
	assert (value as string).str() == 'hi'
	if value is string {
		assert (value as string).str() == 'hi'
	} else {
		assert false
	}
}

fn test_interface_as_string_str_in_match() {
	assert interface_as_match(AsStringAny('match')) == 'match'
	assert interface_as_match(AsStringAny(42)) == '?'
}

fn test_interface_as_string_str_on_selector_and_index() {
	holder := AsStringHolder{ value: AsStringAny('field') }
	if holder.value is string {
		assert (holder.value as string).str() == 'field'
	} else {
		assert false
	}
	items := [AsStringAny('index')]
	if items[0] is string {
		assert (items[0] as string).str() == 'index'
	} else {
		assert false
	}
}

fn test_interface_as_struct_str_preserves_boxing() {
	for i, value in [AsStringAny(&AsStringRecord{ label: 'pointer' }),
		AsStringAny(AsStringRecord{ label: 'value' })] {
		expected := if i == 0 { '&record(pointer)' } else { 'record(value)' }
		assert interface_as_record_through_pointer(&value) == expected
		if value is AsStringRecord {
			assert (value as AsStringRecord).str() == expected
			assert (value as AsStringCustom).str() == '&record(${value.label})'
		} else {
			assert false
		}
	}
}

interface InterpolationNamed {
	name() string
}

struct InterpolationRecord {
	label string
}

fn (r &InterpolationRecord) name() string {
	return r.label
}

struct InterpolationCustom {
	label string
}

fn (r &InterpolationCustom) name() string {
	return r.label
}

fn (r &InterpolationCustom) str() string {
	return 'custom(${r.label})'
}

interface InterpolationAny {}

fn interpolate_explicit_pointer(item InterpolationNamed) string {
	if item is &InterpolationRecord {
		return '${item}'
	}
	return ''
}

fn interpolate_match(item InterpolationNamed) string {
	return match item {
		InterpolationRecord { '${item}' }
		else { '' }
	}
}

fn interpolate_after_assert(item InterpolationNamed) string {
	assert item is InterpolationRecord
	return '${item}'
}

fn test_interface_struct_smartcast_interpolation() {
	for item in [InterpolationNamed(&InterpolationRecord{ label: 'pointer' }),
		InterpolationNamed(InterpolationRecord{ label: 'value' })] {
		expected := "&InterpolationRecord{\n    label: '${item.name()}'\n}"
		assert interpolate_explicit_pointer(item) == expected
		assert interpolate_match(item) == expected
		assert interpolate_after_assert(item) == expected
		if item is InterpolationRecord {
			assert '${item}' == expected
			assert '${item:s}' == expected
		} else {
			assert false
		}
	}
}

fn test_interface_smartcast_pointer_format_uses_original_address() {
	record := &InterpolationRecord{ label: 'pointer' }
	item := InterpolationNamed(record)
	if item is InterpolationRecord {
		assert '${item:p}' == '${record:p}'
	} else {
		assert false
	}
}

fn test_interface_smartcast_interpolation_with_custom_str() {
	for item in [InterpolationNamed(&InterpolationCustom{ label: 'pointer' }),
		InterpolationNamed(InterpolationCustom{ label: 'value' })] {
		expected := '&custom(${item.name()})'
		if item is InterpolationCustom {
			assert '${item}' == expected
			assert '${item:s}' == expected
		} else {
			assert false
		}
	}
}

fn custom_str_through_interface_pointer(item &InterpolationNamed) string {
	return match item {
		InterpolationCustom { item.str() }
		else { '' }
	}
}

fn test_interface_smartcast_custom_str_preserves_boxing() {
	for i, item in [InterpolationNamed(&InterpolationCustom{ label: 'pointer' }),
		InterpolationNamed(InterpolationCustom{ label: 'value' })] {
		expected := if i == 0 { '&custom(pointer)' } else { 'custom(value)' }
		assert custom_str_through_interface_pointer(&item) == expected
		if item is InterpolationCustom {
			assert item.str() == expected
		} else {
			assert false
		}
	}
}

fn test_interface_scalar_smartcast_interpolation() {
	item := InterpolationAny('value')
	if item is string {
		assert '${item}' == 'value'
		assert '${item:s}' == 'value'
	} else {
		assert false
	}
}

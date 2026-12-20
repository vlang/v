module json2

@[inline]
fn json_attr_value(attr VAttribute) ?string {
	if attr.name != 'json' || !attr.has_arg {
		return none
	}
	return attr.arg
}

@[inline]
fn enum_uses_json_as_number[T]() bool {
	$for attr in T.attributes {
		if attr.name == 'json_as_number' {
			return true
		}
	}
	$if T is $alias {
		// The alias has its own attributes. A reflected member has the declaring enum's type.
		$for member in T.values {
			return enum_decl_uses_json_as_number(member.value)
		}
	}
	return false
}

@[inline]
fn enum_decl_uses_json_as_number[E](_ E) bool {
	return enum_uses_json_as_number[E]()
}

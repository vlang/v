module von

// value returns the Value at a dotted path such as 'db.host'.
pub fn (doc &Document) value(path string) ?Value {
	if path == '' {
		return none
	}
	return fields_value(doc.fields, path.split('.'))
}

// set replaces the Value at a dotted path such as 'db.host', creating missing
// nested objects along the way.
pub fn (mut doc Document) set(path string, value Value) ! {
	parts := path.split('.')
	for part in parts {
		if part == '' {
			return error('von: empty path segment in "${path}"')
		}
	}
	fields_set(mut doc.fields, parts, value)!
}

fn fields_value(fields []Field, parts []string) ?Value {
	if parts.len == 0 {
		return none
	}
	for field in fields {
		if field.name == parts[0] {
			if parts.len == 1 {
				return field.value
			}
			return object_value(field.value, parts[1..])
		}
	}
	return none
}

fn object_value(val Value, parts []string) ?Value {
	if parts.len == 0 {
		return none
	}
	match val {
		[]Field {
			return fields_value(val, parts)
		}
		map[string]Value {
			child := val[parts[0]] or { return none }
			if parts.len == 1 {
				return child
			}
			return object_value(child, parts[1..])
		}
		else {
			return none
		}
	}
}

fn object_fields(val Value) ?[]Field {
	match val {
		[]Field {
			return val
		}
		map[string]Value {
			mut fields := []Field{}
			for key, item in val {
				fields << Field{
					name:   key.clone()
					value:  item
					line:   1
					column: 1
				}
			}
			return fields
		}
		else {
			return none
		}
	}
}

fn fields_set(mut fields []Field, parts []string, value Value) ! {
	for i, field in fields {
		if field.name == parts[0] {
			if parts.len == 1 {
				fields[i].value = value
			} else {
				mut child := object_fields(field.value) or {
					return error('von: cannot descend into "${parts[0]}"')
				}
				fields_set(mut child, parts[1..], value)!
				fields[i].value = Value(child)
			}
			return
		}
	}
	if parts.len == 1 {
		fields << Field{
			name:   parts[0].clone()
			value:  value
			line:   1
			column: 1
		}
		return
	}
	mut child := []Field{}
	fields_set(mut child, parts[1..], value)!
	fields << Field{
		name:   parts[0].clone()
		value:  Value(child)
		line:   1
		column: 1
	}
}

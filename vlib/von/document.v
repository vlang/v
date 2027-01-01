module von

struct PathPart {
	name     string
	index    int
	is_index bool
}

fn parse_path(path string) ![]PathPart {
	mut parts := []PathPart{}
	mut i := 0
	for i < path.len {
		c := path[i]
		if c == `.` {
			return error('von: empty path segment in "${path}"')
		}
		if c == `[` {
			start := i + 1
			i++
			for i < path.len && path[i].is_digit() {
				i++
			}
			if i == start || i >= path.len || path[i] != `]` {
				return error('von: invalid array index in path "${path}"')
			}
			index := parse_path_index(path[start..i]) or {
				return error('von: array index out of range in path "${path}"')
			}
			parts << PathPart{ index: index, is_index: true }
			i++
			if i < path.len && path[i] == `.` {
				i++
				if i >= path.len || path[i] == `.` || path[i] == `[` {
					return error('von: empty path segment in "${path}"')
				}
			}
			continue
		}
		start := i
		for i < path.len && path[i] != `.` && path[i] != `[` {
			i++
		}
		parts << PathPart{ name: path[start..i] }
		if i < path.len && path[i] == `.` {
			i++
			if i >= path.len || path[i] == `.` || path[i] == `[` {
				return error('von: empty path segment in "${path}"')
			}
		}
	}
	return parts
}

fn parse_path_index(text string) ?int {
	mut n := 0
	for c in text.bytes() {
		n = n * 10 + int(c - `0`)
		if n > 1000000 {
			return none
		}
	}
	return n
}

// value returns the Value at a dotted/indexed path such as 'db.host' or
// 'hosts[0]'. It returns none when the path does not exist.
pub fn (doc &Document) value(path string) ?Value {
	parts := parse_path(path) or { return none }
	if parts.len == 0 || parts[0].is_index {
		return none
	}
	return fields_value(doc.fields, parts)
}

// set replaces the Value at a dotted/indexed path such as 'db.host' or
// 'hosts[1]', creating missing objects and extending arrays as needed.
pub fn (mut doc Document) set(path string, value Value) ! {
	if path == '' {
		return error('von: empty path')
	}
	parts := parse_path(path)!
	if parts.len == 0 || parts[0].is_index {
		return error('von: path must start with a field name: "${path}"')
	}
	fields_set(mut doc.fields, parts, value)!
}

fn fields_value(fields []Field, parts []PathPart) ?Value {
	if parts.len == 0 {
		return none
	}
	if parts[0].is_index {
		return none
	}
	for field in fields {
		if field.name == parts[0].name {
			if parts.len == 1 {
				return field.value
			}
			return value_at(field.value, parts[1..])
		}
	}
	return none
}

fn value_at(val Value, parts []PathPart) ?Value {
	if parts.len == 0 {
		return val
	}
	if parts[0].is_index {
		match val {
			[]Value {
				if parts[0].index >= val.len {
					return none
				}
				return value_at(val[parts[0].index], parts[1..])
			}
			else { return none }
		}
	}
	match val {
		[]Field {
			return fields_value(val, parts)
		}
		map[string]Value {
			child := val[parts[0].name] or { return none }
			return value_at(child, parts[1..])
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

fn fields_set(mut fields []Field, parts []PathPart, value Value) ! {
	if parts.len == 0 || parts[0].is_index {
		return error('von: expected a field name in path')
	}
	for i, field in fields {
		if field.name == parts[0].name {
			if parts.len == 1 {
				fields[i].value = value
			} else {
				fields[i].value = set_in_value(field.value, parts[1..], value)!
			}
			return
		}
	}
	mut child := value
	if parts.len > 1 {
		child = if parts[1].is_index { Value([]Value{}) } else { Value([]Field{}) }
		child = set_in_value(child, parts[1..], value)!
	}
	fields << Field{
		name:   parts[0].name.clone()
		value:  child
		line:   1
		column: 1
	}
}

fn set_in_value(current Value, parts []PathPart, value Value) !Value {
	if parts.len == 0 {
		return value
	}
	if parts[0].is_index {
		mut items := []Value{}
		match current {
			[]Value { items = current.clone() }
			Null {}
			else { return error('von: cannot index a non-array value') }
		}
		return Value(array_set(items, parts, value)!)
	}
	mut obj := match current {
		Null { []Field{} }
		else {
			object_fields(current) or {
				return error('von: cannot descend into a non-object value')
			}
		}
	}
	fields_set(mut obj, parts, value)!
	return Value(obj)
}

fn array_set(items []Value, parts []PathPart, value Value) ![]Value {
	mut out := items.clone()
	idx := parts[0].index
	if idx > out.len {
		return error('von: array index ${idx} is beyond length ${items.len}')
	}
	for out.len <= idx {
		out << Value(null)
	}
	if parts.len == 1 {
		out[idx] = value
		return out
	}
	out[idx] = set_in_value(clone_value(out[idx]), parts[1..], value)!
	return out
}

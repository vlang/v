module yaml

// KeyPart is a segment of a dotted key. Brackets in a quoted name are not array indices.
struct KeyPart {
	name   string
	quoted bool
}

fn (a Any) value_(current Any, key []KeyPart) ?Any {
	if key.len == 0 {
		return none
	}
	mut k := key[0].name
	mut indices := []int{}
	if !key[0].quoted {
		k, indices = parse_array_key(k)?
	}
	mut value := current
	if current is map[string]Any {
		value = current[k] or { return none }
	} else if k != '' {
		return none
	}
	for index in indices {
		if value is []Any {
			value = value[index] or { return none }
		} else {
			return none
		}
	}

	if key.len <= 1 {
		return value
	}
	return match value {
		[]Any, map[string]Any { a.value_(value, key[1..]) }
		else { none }
	}
}

fn parse_dotted_key(key string) ![]KeyPart {
	mut out := []KeyPart{}
	mut buf := ''
	mut in_string := false
	mut delimiter := u8(` `)
	for ch in key {
		if ch in [`"`, `'`] {
			if !in_string {
				delimiter = ch
				in_string = true
				continue
			}
			if ch == delimiter {
				in_string = false
				if buf != '' {
					out << KeyPart{ name: buf, quoted: true }
				}
				buf = ''
				delimiter = ` `
				continue
			}
		}
		buf += ch.ascii_str()
		if !in_string && ch == `.` {
			buf = buf[..buf.len - 1]
			if buf != '' {
				out << KeyPart{ name: buf }
			}
			buf = ''
		}
	}
	if buf != '' {
		out << KeyPart{ name: buf }
	}
	if in_string {
		return error('yaml: missing closing string delimiter `${delimiter.ascii_str()}`')
	}
	return out
}

// parse_array_key separates the array indices from the key, `servers[0][1]` gives `servers` and `[0, 1]`.
// It returns none unless everything after the first `[` is consecutive groups of decimal digits.
fn parse_array_key(key string) ?(string, []int) {
	mut indices := []int{}
	name := key.all_before('[')
	mut rest := key[name.len..]
	for rest != '' {
		if rest[0] != `[` {
			return none
		}
		digits := rest[1..].all_before(']')
		if digits == '' || digits.len + 1 == rest.len || !digits.bytes().all(it.is_digit()) {
			return none
		}
		indices << digits.int()
		rest = rest[digits.len + 2..]
	}
	return name, indices
}
